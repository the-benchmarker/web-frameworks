import 'dart:convert';
import 'dart:io';

import 'package:benchmark_v2/benchmark_v2.dart' as benchmark;
import 'package:benchmark_v2/cluster.dart';
import 'package:mime/mime.dart';
import 'package:stream/stream.dart';

Future<void> main() => runWorkers(startServer);

Future<void> startServer() async {
  final server = StreamServer(
    uriMapping: {
      'get:/': index,
      'get:/user/(?<id>[^/]+)': getUser,
      'post:/user': createUser,
      'get:/serialization': serialize,
      'post:/deserialization': deserialize,
      'post:/upload': upload,
    },
  );

  await server.start(
    address: InternetAddress.anyIPv4,
    port: 3000,
    shared: true,
  );
}

void index(HttpConnect _) {}

void getUser(HttpConnect connect) {
  final id = DefaultRouter.getNamedGroup(connect, 'id')!;
  _json(connect.response, benchmark.user(Uri.decodeComponent(id)));
}

void createUser(HttpConnect _) {}

void serialize(HttpConnect connect) {
  _json(
    connect.response,
    benchmark.serialize(connect.request.uri.queryParametersAll),
  );
}

Future<void> deserialize(HttpConnect connect) async {
  final request = connect.request;
  final response = connect.response;
  if (!benchmark.isJson(request.headers.contentType?.mimeType)) {
    response.statusCode = HttpStatus.unsupportedMediaType;
    return;
  }
  if (request.uri.query.isNotEmpty) {
    response.statusCode = HttpStatus.badRequest;
    return;
  }

  try {
    final data = jsonDecode(await utf8.decoder.bind(request).join());
    _json(response, benchmark.deserialize(data));
  } on FormatException {
    response.statusCode = HttpStatus.badRequest;
  }
}

Future<void> upload(HttpConnect connect) async {
  final request = connect.request;
  final response = connect.response;
  try {
    final type = request.headers.contentType;
    if (type == null || type.mimeType != 'multipart/form-data') {
      response.statusCode = HttpStatus.unsupportedMediaType;
      return;
    }
    final boundary = type.parameters['boundary'];
    if (!benchmark.validBoundary(boundary)) {
      response.statusCode = HttpStatus.badRequest;
      return;
    }

    final parts = MimeMultipartTransformer(boundary!).bind(request);
    _json(response, await benchmark.uploadForm(parts.map(_formPart)));
  } on MimeMultipartException {
    response.statusCode = HttpStatus.badRequest;
  } on HttpException {
    response.statusCode = HttpStatus.badRequest;
  }
}

benchmark.FormPart _formPart(MimeMultipart part) {
  final header = part.headers['content-disposition'];
  final parameters = header == null
      ? null
      : HeaderValue.parse(header).parameters;
  return (
    name: parameters?['name'],
    filename: parameters?['filename'],
    bytes: part,
  );
}

void _json(HttpResponse response, Object? data) {
  if (data == null) {
    response.statusCode = HttpStatus.badRequest;
    return;
  }
  response.headers.contentType = ContentType.json;
  response.write(jsonEncode(data));
}
