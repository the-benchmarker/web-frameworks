import 'dart:convert';
import 'dart:io';
import 'dart:isolate';
import 'dart:typed_data';

import 'package:crypto/crypto.dart';
import 'package:stream/stream.dart';

import 'multipart.dart';

const itemCount = 100;
const maxItemId = 1000000;

final uriMapping = <String, dynamic>{
  'get:/': (HttpConnect connect) {},
  // Other IDs match no route, so they are answered with 404.
  'get:/user/(?<id>[0-9]{8})': getUser,
  'post:/user': (HttpConnect connect) {},
  'get:/serialization': serialize,
  'post:/deserialization': deserialize,
  'post:/upload': upload,
};

final _seedPattern = RegExp(r'^[a-z]{8}$');

/// Converts between objects and UTF-8 bytes without an intermediate string.
final _jsonUtf8 = json.fuse(utf8);

void getUser(HttpConnect connect) {
  sendJson(connect, {'id': DefaultRouter.getNamedGroup(connect, 'id')});
}

void serialize(HttpConnect connect) {
  final Map<String, List<String>> query;
  try {
    query = connect.request.uri.queryParametersAll;
  } catch (_) {
    throw Http400.fromConnect(connect); // malformed percent-encoding
  }

  final seeds = query['seed'];
  if (query.length != 1 ||
      seeds == null ||
      seeds.length != 1 ||
      !_seedPattern.hasMatch(seeds.first)) {
    throw Http400.fromConnect(connect);
  }

  final seed = seeds.first;
  sendJson(connect, List.generate(itemCount, (_) => {'seed': seed}));
}

Future<void> deserialize(HttpConnect connect) async {
  if (!isJson(contentTypeOf(connect)?.mimeType)) {
    throw HttpStatusException.fromConnect(
      connect,
      HttpStatus.unsupportedMediaType,
    );
  }
  if (connect.request.uri.query.isNotEmpty) {
    throw Http400.fromConnect(connect);
  }

  final body = await readBody(connect.request);
  final Object? data;
  try {
    data = _jsonUtf8.decode(body);
  } on FormatException {
    throw Http400.fromConnect(connect);
  }

  final items = data is Map ? data['items'] : null;
  if (items is! List || items.length != itemCount) {
    throw Http400.fromConnect(connect);
  }

  int checksum = 0;
  for (final item in items) {
    final id = item is Map ? item['id'] : null;
    // An integral double, such as 2.0, is valid.
    if (id is! num || id < 0 || id > maxItemId || id != id.toInt()) {
      throw Http400.fromConnect(connect);
    }
    checksum += id.toInt();
  }

  sendJson(connect, {'count': items.length, 'checksum': checksum});
}

Future<void> upload(HttpConnect connect) async {
  final contentType = contentTypeOf(connect);
  if (contentType?.mimeType != 'multipart/form-data') {
    throw HttpStatusException.fromConnect(
      connect,
      HttpStatus.unsupportedMediaType,
    );
  }

  final body = await readBody(connect.request);
  final Uint8List file;
  try {
    file = singleFile(body, contentType!.parameters['boundary'], 'file');
  } on FormatException {
    throw Http400.fromConnect(connect);
  }

  sendJson(connect, {
    'first_byte': file.isEmpty ? null : file.first,
    'last_byte': file.isEmpty ? null : file.last,
    'checksum': sha256.convert(file).toString(),
  });
}

/// The request's media type, or null if it is missing or can't be parsed.
ContentType? contentTypeOf(HttpConnect connect) {
  try {
    return connect.request.headers.contentType;
  } on HttpException {
    return null;
  }
}

bool isJson(String? mimeType) =>
    mimeType == 'application/json' ||
    mimeType == 'text/x-json' ||
    mimeType == 'application/jsonrequest' ||
    (mimeType != null && mimeType.endsWith('+json'));

Future<Uint8List> readBody(HttpRequest request) async {
  final builder = BytesBuilder(copy: false);
  await for (final chunk in request) {
    builder.add(chunk);
  }
  return builder.takeBytes();
}

void sendJson(HttpConnect connect, Object data) {
  final bytes = _jsonUtf8.encode(data);
  connect.response
    ..headers.contentType = ContentType.json
    ..contentLength = bytes.length
    ..add(bytes);
}

Future<void> runServer([Object? _]) async {
  await StreamServer(uriMapping: uriMapping)
      .start(address: InternetAddress.anyIPv4, port: 3000, shared: true);
}

Future<void> main() async {
  // One server per core; the isolates share the listening socket.
  for (int i = Platform.numberOfProcessors - 1; i > 0; i--) {
    await Isolate.spawn(runServer, null);
  }

  await runServer();
}
