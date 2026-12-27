import 'dart:convert';
import 'dart:io';
import 'dart:typed_data';

const _cr = 13, _lf = 10, _space = 32, _tab = 9, _dash = 45;

// RFC 2046, section 5.1.1: at most 70 characters, not ending with a space.
final _boundaryPattern = RegExp(
  r"^[0-9A-Za-z'()+_,./:=? -]{0,69}[0-9A-Za-z'()+_,./:=?-]$",
);
final _headerEnd = ascii.encode('\r\n\r\n');
final _folding = RegExp(r'\r\n[ \t]+');

/// Returns the content of the only file uploaded as [field] in a
/// `multipart/form-data` [body].
///
/// File inputs without a selected file (`filename=""`) are ignored.
///
/// Throws a [FormatException] if the body or the boundary is malformed, or if
/// [field] is missing, repeated or not a file.
Uint8List singleFile(Uint8List body, String? boundary, String field) {
  if (boundary == null || !_boundaryPattern.hasMatch(boundary)) {
    throw const FormatException('Invalid boundary');
  }

  final delimiter = ascii.encode('\r\n--$boundary');
  Uint8List? file;

  // The first delimiter needs no preceding line break.
  int pos = _startsWith(body, Uint8List.sublistView(delimiter, 2), 0)
      ? delimiter.length - 2
      : _nextDelimiter(body, delimiter, 0) + delimiter.length;

  while (!_isClosing(body, pos)) {
    // Keep the line break before the headers, so a part without any headers
    // still ends them with an empty line.
    final headerStart = _lineEnd(body, pos);
    if (headerStart < 0) {
      throw const FormatException('Invalid delimiter');
    }
    final headerEnd = _indexOf(body, _headerEnd, headerStart);
    if (headerEnd < 0) {
      throw const FormatException('Incomplete headers');
    }

    final start = headerEnd + _headerEnd.length;
    // The delimiter may directly follow the headers of an empty part.
    final end = _nextDelimiter(body, delimiter, start - 2);
    final disposition = _disposition(
      latin1.decode(Uint8List.sublistView(body, headerStart, headerEnd)),
    );

    if (disposition.parameters['name'] == field) {
      final filename = disposition.parameters['filename'];
      if (filename == null) {
        throw FormatException('Not a file: $field');
      }
      if (filename.isNotEmpty) {
        if (file != null) {
          throw FormatException('Repeated file: $field');
        }
        file = end < start
            ? Uint8List(0)
            : Uint8List.sublistView(body, start, end);
      }
    }
    pos = end + delimiter.length;
  }

  return file ?? (throw FormatException('Missing file: $field'));
}

HeaderValue _disposition(String headers) {
  for (final line in headers.replaceAll(_folding, ' ').split('\r\n')) {
    final colon = line.indexOf(':');
    if (colon < 0 ||
        line.substring(0, colon).toLowerCase() != 'content-disposition') {
      continue;
    }

    final HeaderValue value;
    try {
      value = HeaderValue.parse(line.substring(colon + 1).trim());
    } on HttpException {
      break;
    }
    if (value.value.toLowerCase() == 'form-data' &&
        value.parameters['name'] != null) {
      return value;
    }
    break;
  }
  throw const FormatException('Invalid Content-Disposition');
}

/// The index of the next [delimiter] that ends a line. File content may hold
/// text that only starts like one.
int _nextDelimiter(Uint8List body, Uint8List delimiter, int start) {
  for (; ; ++start) {
    start = _indexOf(body, delimiter, start);
    if (start < 0) {
      throw const FormatException('Missing delimiter');
    }

    final end = start + delimiter.length;
    if (_isClosing(body, end) || _lineEnd(body, end) >= 0) {
      return start;
    }
  }
}

bool _isClosing(Uint8List body, int pos) =>
    pos + 1 < body.length && body[pos] == _dash && body[pos + 1] == _dash;

/// The index of the line break at [pos], after optional white space, or -1.
int _lineEnd(Uint8List body, int pos) {
  while (pos < body.length && (body[pos] == _space || body[pos] == _tab)) {
    ++pos;
  }
  return pos + 1 < body.length && body[pos] == _cr && body[pos + 1] == _lf
      ? pos
      : -1;
}

/// [pattern] must start with a CR.
int _indexOf(Uint8List body, Uint8List pattern, int start) {
  for (int i = start, last = body.length - pattern.length; i <= last; ++i) {
    if (body[i] == _cr && _startsWith(body, pattern, i)) return i;
  }
  return -1;
}

bool _startsWith(Uint8List body, Uint8List pattern, int start) {
  if (start + pattern.length > body.length) return false;
  for (int i = 0; i < pattern.length; ++i) {
    if (body[start + i] != pattern[i]) return false;
  }
  return true;
}
