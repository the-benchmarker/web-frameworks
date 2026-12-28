import 'dart:convert';
import 'dart:io';

import 'package:benchmark/benchmark.dart' as benchmark;
import 'package:benchmark/cluster.dart';
import 'package:mime/mime.dart';
import 'package:stream/stream.dart';

Future<void> main() => runWorkers(startServer);

Future<void> startServer() async {
  final app = StreamServer(
    uriMapping: {
      'get:/': (HttpConnect _) {},
      'get:/user/(?<id>[0-9]{8})': getUser,
      'post:/user': (HttpConnect _) {},
      'get:/serialization': serialize,
      'post:/deserialization': deserialize,
      'post:/upload': upload,
    },
  );
  await app.start(address: InternetAddress.anyIPv4, port: 3000, shared: true);
}

void getUser(HttpConnect connect) {
  _json(connect, {'id': DefaultRouter.getNamedGroup(connect, 'id')});
}

void serialize(HttpConnect connect) =>
    _json(connect, benchmark.serialize(connect.request.uri));

Future<void> deserialize(HttpConnect connect) async {
  if (!benchmark.isJson(_contentType(connect)?.mimeType)) {
    throw HttpStatusException.fromConnect(
      connect,
      HttpStatus.unsupportedMediaType,
    );
  }
  if (connect.request.uri.query.isNotEmpty) throw Http400.fromConnect(connect);

  try {
    final data = await _jsonUtf8.decoder.bind(connect.request).single;
    _json(connect, benchmark.deserialize(data));
  } on FormatException {
    throw Http400.fromConnect(connect);
  }
}

Future<void> upload(HttpConnect connect) async {
  final type = _contentType(connect);
  if (type == null || type.mimeType != 'multipart/form-data') {
    throw HttpStatusException.fromConnect(
      connect,
      HttpStatus.unsupportedMediaType,
    );
  }
  final boundary = type.parameters['boundary'];
  if (!benchmark.validBoundary(boundary)) throw Http400.fromConnect(connect);

  try {
    final parts = MimeMultipartTransformer(boundary!).bind(connect.request);
    _json(connect, await benchmark.uploadForm(parts));
  } on MimeMultipartException {
    throw Http400.fromConnect(connect);
  } on FormatException {
    throw Http400.fromConnect(connect);
  }
}

ContentType? _contentType(HttpConnect connect) {
  try {
    return connect.request.headers.contentType;
  } on HttpException {
    throw Http400.fromConnect(connect);
  }
}

final _jsonUtf8 = json.fuse(utf8);

void _json(HttpConnect connect, Object? data) {
  if (data == null) throw Http400.fromConnect(connect);
  final bytes = _jsonUtf8.encode(data);
  connect.response
    ..headers.contentType = ContentType.json
    ..contentLength = bytes.length
    ..add(bytes);
}
