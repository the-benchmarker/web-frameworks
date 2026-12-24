/// Work shared by the v2 routes. A null result means invalid input.
library;

import 'dart:io' show HeaderValue, HttpException;

import 'package:crypto/crypto.dart';
import 'package:mime/mime.dart' show MimeMultipart;

const _itemCount = 100;
final _userId = RegExp(r'^[0-9]{8}$');
final _seed = RegExp(r'^[a-z]{8}$');

Map<String, String>? user(String id) =>
    _userId.hasMatch(id) ? {'id': id} : null;

List<Map<String, String>>? serialize(Map<String, List<String>> query) {
  final seed = query['seed']?.singleOrNull;
  if (query.length != 1 || seed == null || !_seed.hasMatch(seed)) return null;

  return List.generate(_itemCount, (_) => {'seed': seed});
}

bool isJson(String? mimeType) =>
    mimeType == 'application/json' ||
    mimeType == 'text/x-json' ||
    mimeType == 'application/jsonrequest' ||
    (mimeType != null && mimeType.endsWith('+json'));

Map<String, int>? deserialize(Object? data) {
  final items = data is Map ? data['items'] : null;
  if (items is! List || items.length != _itemCount) return null;

  var checksum = 0;
  for (final item in items) {
    final id = item is Map ? item['id'] : null;
    if (id is! num || id < 0 || id > 1_000_000) return null;

    // JSON numbers such as 2.0 and 2e0 are valid integral IDs.
    final value = id.toInt();
    if (value != id) return null;
    checksum += value;
  }

  return {'count': items.length, 'checksum': checksum};
}

// RFC 2046 §5.1.1 permits spaces inside a boundary and requires a
// non-space final character.
final _boundary = RegExp(r"^[0-9A-Za-z'()+_,./:=? -]{1,70}$");

bool validBoundary(String? boundary) =>
    boundary != null && _boundary.hasMatch(boundary) && !boundary.endsWith(' ');

// RFC 7578 §4.2 requires a form-data disposition and a field name on every part.
bool validDisposition(HeaderValue disposition) =>
    disposition.value.toLowerCase() == 'form-data' &&
    disposition.parameters['name'] != null;

Map<String, String?>? formParameters(String? header) {
  if (header == null) return null;
  try {
    final disposition = HeaderValue.parse(header);
    return validDisposition(disposition) ? disposition.parameters : null;
  } on HttpException {
    return null;
  }
}

/// Keep reading through the closing boundary, even for duplicate files.
/// The multipart decoder reports truncated input on the outer stream.
Future<Map<String, Object?>?> uploadForm(Stream<MimeMultipart> parts) async {
  Future<Map<String, Object?>>? result;
  var invalid = false;
  await for (final part in parts) {
    final field = formParameters(part.headers['content-disposition']);
    if (field == null) {
      invalid = true;
    } else if (field['name'] == 'file' && field['filename'] != '') {
      if (field['filename'] != null && result == null) {
        result = upload(part);
        continue;
      }
      invalid = true;
    }
    part.drain<void>().ignore();
  }
  return invalid ? null : await result;
}

Future<Map<String, Object?>> upload(Stream<List<int>> file) async {
  int? firstByte;
  int? lastByte;
  final bytes = file.map((chunk) {
    if (chunk.isNotEmpty) {
      firstByte ??= chunk.first;
      lastByte = chunk.last;
    }
    return chunk;
  });
  final checksum = await sha256.bind(bytes).single;
  return _uploadResult(firstByte, lastByte, checksum);
}

/// For synchronous handlers that already have the complete file in memory.
Map<String, Object?> uploadBytes(List<int> file) =>
    _uploadResult(file.firstOrNull, file.lastOrNull, sha256.convert(file));

Map<String, Object?> _uploadResult(int? first, int? last, Digest checksum) => {
  'first_byte': first,
  'last_byte': last,
  'checksum': checksum.toString(),
};
