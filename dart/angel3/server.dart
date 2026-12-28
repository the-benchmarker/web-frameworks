import 'dart:convert';
import 'dart:io';

import 'package:angel3_framework/angel3_framework.dart';
import 'package:angel3_framework/http.dart';
import 'package:benchmark/benchmark.dart' as benchmark;
import 'package:benchmark/cluster.dart';
import 'package:logging/logging.dart';

Future<void> main() => runWorkers(startServer);

Future<void> startServer() async {
  final app = Angel(
    environment: const AngelEnvironment('production'),
    logger: Logger.detached('angel'),
  );
  app
    ..get('/', empty)
    ..get('/user/:id', getUser)
    ..post('/user', empty)
    ..get('/serialization', serialize)
    ..post('/deserialization', deserialize)
    ..post('/upload', upload);

  await AngelHttp.custom(
    app,
    startShared,
    useZone: false,
  ).startServer(InternetAddress.anyIPv4, 3000);
}

void empty(RequestContext _, ResponseContext _) {}

Future<void> getUser(RequestContext req, ResponseContext res) =>
    _json(res, benchmark.user(req.params['id']));

Future<void> serialize(RequestContext req, ResponseContext res) =>
    _json(res, benchmark.serialize(req.uri!));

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
    final data = await json.fuse(utf8).decoder.bind(req.body!).single;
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
  final file = req.uploadedFiles!
      .where((part) => part.name == 'file' && part.filename != '')
      .singleOrNull;
  if (file == null ||
      file.filename == null ||
      req.bodyFieldsAll.containsKey('file')) {
    res.statusCode = HttpStatus.badRequest;
    return;
  }

  final upload = await benchmark.Upload.fromStream(file.data);
  await res.json(upload.toJson());
}

Future<void> _json(ResponseContext res, Object? data) async {
  if (data == null) {
    res.statusCode = HttpStatus.badRequest;
    return;
  }
  await res.json(data);
}
