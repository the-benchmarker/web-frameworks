/// Work shared by the v2 routes. A null result means invalid input.
library;

import 'package:crypto/crypto.dart';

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

bool isJson(String? mimeType) {
  final type = mimeType?.split(';').first.trim().toLowerCase();
  return type == 'application/json' ||
      type == 'text/x-json' ||
      type == 'application/jsonrequest' ||
      (type != null && type.contains('/') && type.endsWith('+json'));
}

Map<String, int>? deserialize(Object? data) {
  final items = data is Map ? data['items'] : null;
  if (items is! List || items.length != _itemCount) return null;

  var checksum = 0;
  for (final item in items) {
    final id = item is Map ? item['id'] : null;
    if (id is! num || !id.isFinite || id < 0 || id > 1_000_000) return null;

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
  return {
    'first_byte': firstByte,
    'last_byte': lastByte,
    'checksum': checksum.toString(),
  };
}
