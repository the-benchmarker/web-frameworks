import 'dart:convert';
import 'dart:io';

import 'package:benchmark_v2/benchmark_v2.dart' as benchmark;
import 'package:benchmark_v2/cluster.dart';
import 'package:mime/mime.dart';
import 'package:shelf/shelf.dart';
import 'package:shelf/shelf_io.dart' as shelf_io;
import 'package:shelf_multipart/shelf_multipart.dart';
import 'package:shelf_router/shelf_router.dart';

Future<void> main() => runWorkers(startServer);

Future<void> startServer() async {
  final app = Router()
    ..get('/', index)
    ..get('/user/<id>', getUser)
    ..post('/user', createUser)
    ..get('/serialization', serialize)
    ..post('/deserialization', deserialize)
    ..post('/upload', upload);

  await shelf_io.serve(app, '0.0.0.0', 3000, shared: true);
}

Response index(Request _) => Response.ok('');

Response getUser(Request _, String id) => _json(benchmark.user(id));

Response createUser(Request _) => Response.ok('');

Response serialize(Request request) =>
    _json(benchmark.serialize(request.requestedUri.queryParametersAll));

Future<Response> deserialize(Request request) async {
  if (!benchmark.isJson(request.mimeType)) {
    return Response(HttpStatus.unsupportedMediaType);
  }
  if (request.requestedUri.query.isNotEmpty) return Response.badRequest();

  try {
    final data = jsonDecode(await request.readAsString());
    return _json(benchmark.deserialize(data));
  } on FormatException {
    return Response.badRequest();
  }
}

Future<Response> upload(Request request) async {
  try {
    if (request.mimeType != 'multipart/form-data') {
      return Response(HttpStatus.unsupportedMediaType);
    }
    final form = request.formData();
    if (form == null || !benchmark.validBoundary(form.boundary)) {
      return Response.badRequest();
    }

    final parts = form.formData.map(
      (field) =>
          (name: field.name, filename: field.filename, bytes: field.part),
    );
    return _json(await benchmark.uploadForm(parts));
  } on MimeMultipartException {
    return Response.badRequest();
  } on FormatException {
    return Response.badRequest();
  }
}

Response _json(Object? data) => data == null
    ? Response.badRequest()
    : Response.ok(
        jsonEncode(data),
        headers: const {'content-type': 'application/json'},
      );
