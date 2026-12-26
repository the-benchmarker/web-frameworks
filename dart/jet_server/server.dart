import 'dart:convert';
import 'dart:io' show ContentType, HttpDate, HttpException, Platform;
import 'dart:typed_data';

import 'routing.dart' as benchmark;
import 'cluster.dart';

import 'package:jet_server/jet_server.dart';

import 'io_server.dart' show serveDartIo;
import 'multipart.dart';

Future<void> main() => runWorkers(startServer);

Future<void> startServer() => Platform.isLinux
    ? JetServer(handler: handleRequest, port: 3000, reusePort: true).serve()
    : serveDartIo(handleRequest);

Uint8List handleRequest(HttpRequest request) {
  final response = request.response;
  try {
    final method = request.read(request.method);
    final uri = Uri.parse(request.read(request.path));
    return switch ((method, uri.pathSegments)) {
      ('GET', []) || ('POST', ['user']) => response.ok,
      ('GET', ['user', final id]) => response.json(benchmark.user(id)),
      ('GET', ['serialization']) => response.json(
        benchmark.serialize(uri.queryParametersAll),
      ),
      ('POST', ['deserialization']) => deserialize(request, uri),
      ('POST', ['upload']) => upload(request),
      _ => response.notFound,
    };
  } on FormatException {
    return response.badRequest;
  } on HttpException {
    return response.badRequest;
  }
}

Uint8List deserialize(HttpRequest request, Uri uri) {
  if (!benchmark.isJson(request.contentType?.mimeType)) {
    return request.response.unsupportedMediaType;
  }
  if (uri.query.isNotEmpty) return request.response.badRequest;

  final data = jsonDecode(utf8.decode(request.body));
  return request.response.json(benchmark.deserialize(data));
}

Uint8List upload(HttpRequest request) {
  final type = request.contentType;
  if (type == null || type.mimeType != 'multipart/form-data') {
    return request.response.unsupportedMediaType;
  }
  final boundary = type.parameters['boundary'];
  if (!benchmark.validBoundary(boundary)) {
    return request.response.badRequest;
  }

  final file = uploadedFile(request.body, boundary!, 'file');
  if (file == null) return request.response.badRequest;
  return request.response.json(benchmark.uploadBytes(file));
}

extension on HttpRequest {
  String read(Slice slice) =>
      String.fromCharCodes(buffer, slice.start, slice.start + slice.len);

  ContentType? get contentType {
    final value = header('content-type');
    return value.len == 0 ? null : ContentType.parse(read(value));
  }

  Uint8List get body {
    final start = findHeadersEnd(buffer, version.start, length);
    return Uint8List.sublistView(buffer, start, length);
  }

  _Responses get response => keepAlive ? _persistent : _close;
}

final _persistent = _Responses('keep-alive');
final _close = _Responses('close');

class _Responses {
  _Responses(this.connection);

  final String connection;
  final _json = JsonUtf8Encoder();
  Uint8List get ok => _encode('200 OK');
  Uint8List get badRequest => _encode('400 Bad Request');
  Uint8List get notFound => _encode('404 Not Found');
  Uint8List get unsupportedMediaType => _encode('415 Unsupported Media Type');

  Uint8List json(Object? data) =>
      data == null ? badRequest : _encode('200 OK', _json.convert(data));

  Uint8List _encode(String status, [List<int>? payload]) {
    final type = payload == null ? '' : 'Content-Type: application/json\r\n';
    final headers = ascii.encode(
      'HTTP/1.1 $status\r\n$type'
      'Date: ${HttpDate.format(DateTime.now().toUtc())}\r\n'
      'Content-Length: ${payload?.length ?? 0}\r\n'
      'Connection: $connection\r\n\r\n',
    );
    if (payload == null) return headers;
    return Uint8List(headers.length + payload.length)
      ..setAll(0, headers)
      ..setAll(headers.length, payload);
  }
}
