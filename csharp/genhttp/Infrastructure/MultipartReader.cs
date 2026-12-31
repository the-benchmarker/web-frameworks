using System.Buffers;
using System.Text;

using GenHTTP.Api.Content;
using GenHTTP.Api.Protocol;

namespace web.Infrastructure;

/// <summary>
/// Streams the files sent with a specific field of a multipart/form-data body (RFC 7578).
/// </summary>
/// <remarks>
/// Uses a single pooled buffer, regardless of the size of the upload. The buffer starts with the
/// delimiter ("\r\n--boundary"), followed by the data that has been received but not been read yet.
/// </remarks>
public sealed class MultipartReader : IDisposable
{
    private const int BufferSize = 64 * 1024;

    private const int MaxBoundaryLength = 70;

    private static readonly SearchValues<byte> BoundaryCharacters
        = SearchValues.Create("0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz'()+_,-./:=? "u8);

    private readonly ReadOnlyMemory<byte> _field;

    private readonly byte[] _buffer;

    private readonly int _delimiterLength;

    private readonly Stream _body;

    private int _start, _end;

    private bool _started;

    #region Get-/Setters

    private ReadOnlySpan<byte> Delimiter => _buffer.AsSpan(0, _delimiterLength);

    private ReadOnlySpan<byte> Available => _buffer.AsSpan(_start, _end - _start);

    #endregion

    #region Initialization

    public MultipartReader(IRequest request, ReadOnlyMemory<byte> field)
    {
        _field = field;
        _buffer = ArrayPool<byte>.Shared.Rent(BufferSize);

        try
        {
            // needs to be copied before the header is released
            _delimiterLength = WriteDelimiter(request, _buffer);

            var body = request.GetBody(HeaderAccess.Release) ?? throw Malformed();

            _body = body.AsStream();
        }
        catch
        {
            Dispose();
            throw;
        }

        // the first delimiter is not preceded by a line break, so add one to find it like all others
        "\r\n"u8.CopyTo(_buffer.AsSpan(_delimiterLength));

        _start = _delimiterLength;
        _end = _start + 2;
    }

    private static int WriteDelimiter(IRequest request, Span<byte> target)
    {
        var contentType = request.Header.Headers.GetEntry(KnownHeaders.ContentType) ?? throw Malformed();

        if (!contentType.Bytes.Span.TryGetParameter("boundary"u8, out var boundary) || !IsValidBoundary(boundary))
        {
            throw Malformed();
        }

        "\r\n--"u8.CopyTo(target);
        boundary.CopyTo(target[4..]);

        return boundary.Length + 4;
    }

    private static bool IsValidBoundary(ReadOnlySpan<byte> boundary)
        => boundary.Length is > 0 and <= MaxBoundaryLength && boundary[^1] != (byte)' ' && !boundary.ContainsAnyExcept(BoundaryCharacters);

    #endregion

    #region Functionality

    /// <summary>
    /// Advances to the next file, skipping other fields and file inputs without a selected file.
    /// The content of the previous file needs to be read before.
    /// </summary>
    /// <returns>false, if there are no more files</returns>
    public async ValueTask<bool> NextFileAsync()
    {
        if (!_started)
        {
            await SkipContentAsync();
            _started = true;
        }

        while (!await IsClosedAsync())
        {
            if (await ReadHeadersAsync())
            {
                return true;
            }

            await SkipContentAsync();
        }

        return false;
    }

    /// <summary>
    /// Reads the next piece of the current file.
    /// </summary>
    /// <returns>A view on the buffer that is valid until the next read, empty at the end of the file</returns>
    public async ValueTask<ReadOnlyMemory<byte>> ReadAsync()
    {
        while (true)
        {
            var length = Available.IndexOf(Delimiter);

            if (length == 0)
            {
                _start += _delimiterLength;
                return default;
            }

            if (length < 0)
            {
                // the remainder might be the beginning of a delimiter
                length = _end - _start - _delimiterLength + 1;
            }

            if (length > 0)
            {
                var content = _buffer.AsMemory(_start, length);

                _start += length;

                return content;
            }

            await FillAsync();
        }
    }

    private async ValueTask SkipContentAsync()
    {
        while (!(await ReadAsync()).IsEmpty) { }
    }

    private async ValueTask<bool> IsClosedAsync()
    {
        while (_end - _start < 2)
        {
            await FillAsync();
        }

        return Available.StartsWith("--"u8);
    }

    /// <summary>
    /// Reads the headers of a part, including the empty line that terminates them.
    /// </summary>
    /// <returns>true, if the part is a file uploaded with the requested field</returns>
    private async ValueTask<bool> ReadHeadersAsync()
    {
        // remainder of the delimiter line
        if (!(await ReadLineAsync()).Span.Trim(" \t"u8).IsEmpty)
        {
            throw Malformed();
        }

        var isFile = false;

        while (true)
        {
            var line = await ReadLineAsync();

            if (line.IsEmpty)
            {
                return isFile;
            }

            var separator = line.Span.IndexOf((byte)':');

            if (separator < 0)
            {
                throw Malformed();
            }

            if (Ascii.EqualsIgnoreCase(line.Span[..separator], "Content-Disposition"u8))
            {
                isFile = IsFile(line.Span[(separator + 1)..]);
            }
        }
    }

    private bool IsFile(ReadOnlySpan<byte> disposition)
    {
        return disposition.TryGetParameter("name"u8, out var name) && name.SequenceEqual(_field.Span)
            && disposition.TryGetParameter("filename"u8, out var fileName) && !fileName.IsEmpty;
    }

    private async ValueTask<ReadOnlyMemory<byte>> ReadLineAsync()
    {
        int length;

        while ((length = Available.IndexOf("\r\n"u8)) < 0)
        {
            await FillAsync();
        }

        var line = _buffer.AsMemory(_start, length);

        _start += length + 2;

        return line;
    }

    private async ValueTask FillAsync()
    {
        Available.CopyTo(_buffer.AsSpan(_delimiterLength));

        _end -= _start - _delimiterLength;
        _start = _delimiterLength;

        // returns zero if the body ended or if there is a header line that exceeds the buffer
        var read = await _body.ReadAsync(_buffer.AsMemory(_end));

        if (read == 0)
        {
            throw Malformed();
        }

        _end += read;
    }

    private static ProviderException Malformed() => new(ResponseStatus.BadRequest, "Malformed multipart body");

    #endregion

    #region IDisposable Support

    public void Dispose() => ArrayPool<byte>.Shared.Return(_buffer);

    #endregion

}
