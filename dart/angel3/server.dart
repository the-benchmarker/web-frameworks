import 'dart:convert';
import 'dart:io';

import 'package:angel3_framework/angel3_framework.dart';
import 'package:angel3_framework/http.dart';
import 'package:benchmark_v2/benchmark_v2.dart' as benchmark;
import 'package:benchmark_v2/cluster.dart';
import 'package:logging/logging.dart';

Future<void> main() => runWorkers(startServer);

Future<void> startServer() async {
  final app = Angel(
    environment: const AngelEnvironment('production'),
    logger: Logger.detached('angel'),
  );
  app
    ..get('/', index)
    ..get('/user/:id', getUser)
    ..post('/user', createUser)
    ..get('/serialization', serialize)
    ..post('/deserialization', deserialize)
    ..post('/upload', upload);

  await AngelHttp.custom(
    app,
    startShared,
    useZone: false,
  ).startServer(InternetAddress.anyIPv4, 3000);
}

void index(RequestContext req, ResponseContext res) {}

Future<void> getUser(RequestContext req, ResponseContext res) =>
    _json(res, benchmark.user(req.params['id']));

void createUser(RequestContext req, ResponseContext res) {}

Future<void> serialize(RequestContext req, ResponseContext res) =>
    _json(res, benchmark.serialize(req.uri!.queryParametersAll));

Future<void> deserialize(RequestContext req, ResponseContext res) async {
  if (!benchmark.isJson(req.headers?.contentType?.mimeType)) {
    res.statusCode = HttpStatus.unsupportedMediaType;
    return;
  }
  if (req.uri!.query.isNotEmpty) {
    res.statusCode = HttpStatus.badRequest;
    return;
  }

  try {
    final data = jsonDecode(await utf8.decoder.bind(req.body!).join());
    await _json(res, benchmark.deserialize(data));
  } on FormatException {
    res.statusCode = HttpStatus.badRequest;
  }
}

Future<void> upload(RequestContext req, ResponseContext res) async {
  final type = req.headers?.contentType;
  if (type == null || type.mimeType != 'multipart/form-data') {
    res.statusCode = HttpStatus.unsupportedMediaType;
    return;
  }
  if (!benchmark.validBoundary(type.parameters['boundary'])) {
    res.statusCode = HttpStatus.badRequest;
    return;
  }

  await req.parseBody();
  final files = req.uploadedFiles!;
  final file = files
      .where((part) => part.name == 'file' && part.filename != '')
      .singleOrNull;
  if (file == null ||
      file.filename == null ||
      req.bodyFieldsAll.containsKey('file') ||
      files.any(
        (part) => !benchmark.validDisposition(part.formData.contentDisposition),
      )) {
    res.statusCode = HttpStatus.badRequest;
    return;
  }

  await res.json(await benchmark.upload(file.data));
}

Future<void> _json(ResponseContext res, Object? data) async {
  if (data == null) {
    res.statusCode = HttpStatus.badRequest;
    return;
  }
  await res.json(data);
}
