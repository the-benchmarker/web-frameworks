using System.Text;

namespace web.Infrastructure;

public static class HeaderParameters
{

    /// <summary>
    /// Reads a parameter from a header value such as <c>form-data; name="file"</c>.
    /// </summary>
    public static bool TryGetParameter(this ReadOnlySpan<byte> header, ReadOnlySpan<byte> name, out ReadOnlySpan<byte> value)
    {
        var separator = header.IndexOf((byte)';');

        while (separator >= 0)
        {
            header = header[(separator + 1)..];

            var assignment = header.IndexOf((byte)'=');

            if (assignment < 0)
            {
                break;
            }

            var key = header[..assignment].Trim(" \t"u8);

            header = header[(assignment + 1)..].TrimStart(" \t"u8);

            var quoted = header.StartsWith((byte)'"');

            if (quoted)
            {
                var end = FindClosingQuote(header);

                if (end < 0)
                {
                    break;
                }

                value = header[1..end];
                header = header[(end + 1)..];
            }
            else
            {
                value = header;
            }

            separator = header.IndexOf((byte)';');

            if (!quoted)
            {
                value = (separator < 0 ? header : header[..separator]).TrimEnd(" \t"u8);
            }

            if (Ascii.EqualsIgnoreCase(key, name))
            {
                return true;
            }
        }

        value = default;
        return false;
    }

    private static int FindClosingQuote(ReadOnlySpan<byte> header)
    {
        for (var i = 1; i < header.Length; i++)
        {
            if (header[i] == (byte)'\\')
            {
                i++;
            }
            else if (header[i] == (byte)'"')
            {
                return i;
            }
        }

        return -1;
    }

}
