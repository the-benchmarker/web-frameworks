import 'dart:io' show HeaderValue;
import 'dart:typed_data';

import 'package:jet_server/jet_server.dart' show findHeadersEnd;

final _disposition = RegExp(
  r'(?:^|\r\n)content-disposition:[ \t]*([^\r\n]+)',
  caseSensitive: false,
);

/// Jet Server calls a synchronous handler with a complete request buffer.
/// Only decode headers and delimiters. Hash the original file bytes.
Uint8List? uploadedFile(Uint8List body, String boundary, String field) {
  Uint8List? file;
  for (final part in _parts(body, boundary)) {
    final start = findHeadersEnd(body, part.start, part.end);
    if (start == -1) return null;

    final headers = String.fromCharCodes(body, part.start, start);
    final value = _disposition.allMatches(headers).singleOrNull?[1];
    if (value == null) return null;
    final disposition = HeaderValue.parse(value);
    final name = disposition.parameters['name'];
    if (disposition.value.toLowerCase() != 'form-data' || name == null) {
      return null;
    }

    final filename = disposition.parameters['filename'];
    if (name != field || filename == '') continue;
    if (filename == null || file != null) return null;
    file = Uint8List.sublistView(body, start, part.end);
  }
  return file;
}

/// A boundary is a complete line. The CRLF before it belongs to the
/// delimiter, even when the file itself ends in a newline.
Iterable<({int start, int end})> _parts(Uint8List body, String boundary) sync* {
  const cr = 13, lf = 10, dash = 45, space = 32, tab = 9;
  final marker = '--$boundary';
  final closing = '$marker--';
  int? start;

  for (var i = body.indexOf(dash); i >= 0; i = body.indexOf(dash, i + 1)) {
    if (i != 0 && (i < 2 || body[i - 2] != cr || body[i - 1] != lf)) continue;

    final end = body.indexOf(cr, i);
    if (end != -1 && (end + 1 == body.length || body[end + 1] != lf)) continue;
    var limit = end == -1 ? body.length : end;
    while (body[limit - 1] == space || body[limit - 1] == tab) {
      limit--;
    }
    if (limit - i != marker.length && limit - i != closing.length) continue;
    final line = String.fromCharCodes(body, i, limit);
    if (line != marker && line != closing) continue;

    if (start != null) yield (start: start, end: i - 2);
    if (line == closing) return;
    start = end + 2;
  }
  throw const FormatException('Missing final multipart boundary');
}
