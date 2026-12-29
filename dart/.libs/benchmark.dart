/// Shared v2 payloads. Each framework maps invalid input (null) to HTTP 400.
library;

import 'dart:convert';
import 'dart:typed_data';

export 'multipart.dart';
export 'upload.dart';

const itemCount = 100;
const maxItemId = 1_000_000;
final _userId = RegExp(r'^[0-9]{8}$');
final _seed = RegExp(r'^[a-z]{8}$');

Map<String, String>? user(String id) =>
    _userId.hasMatch(id) ? {'id': id} : null;

List<Map<String, String>>? serialize(Uri uri) {
  try {
    return serializeQuery(uri.queryParametersAll);
  } on FormatException {
    // Uri decodes percent-encoded UTF-8 when the parameters are read.
    return null;
  }
}

List<Map<String, String>>? serializeQuery(Map<String, List<String>> query) {
  final seed = query['seed']?.singleOrNull;
  if (query.length != 1 || seed == null || !_seed.hasMatch(seed)) return null;

  return List.generate(itemCount, (_) => {'seed': seed});
}

bool isJson(String? mimeType) =>
    mimeType == 'application/json' ||
    mimeType == 'text/x-json' ||
    mimeType == 'application/jsonrequest' ||
    (mimeType != null && mimeType.endsWith('+json'));

final _jsonUtf8 = json.fuse(utf8);

Future<Map<String, int>?> deserializeStream(Stream<List<int>> body) async {
  // A syntax error must not cancel a chunked request before its final chunk.
  final bytes = BytesBuilder(copy: false);
  await body.forEach(bytes.add);
  try {
    return deserialize(_jsonUtf8.decode(bytes.takeBytes()));
  } on FormatException {
    return null;
  }
}

Map<String, int>? deserialize(Object? data) {
  final items = data is Map ? data['items'] : null;
  if (items is! List || items.length != itemCount) return null;

  var checksum = 0;
  for (final item in items) {
    final id = item is Map ? item['id'] : null;
    if (id is! num || id < 0 || id > maxItemId) return null;

    // JSON numbers such as 2.0 and 2e0 are valid integral IDs.
    final value = id.toInt();
    if (value != id) return null;
    checksum += value;
  }

  return {'count': items.length, 'checksum': checksum};
}
