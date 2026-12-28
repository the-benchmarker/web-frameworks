import 'dart:async';
import 'dart:convert';
import 'dart:io';

import 'package:benchmark/benchmark.dart' as benchmark;
import 'package:benchmark/cluster.dart';
import 'package:relic/relic.dart';
import 'package:relic_native/relic_native.dart';

Future<void> main() => runWorkers(startServer);

Future<void> startServer() async {
  final app = RelicApp()
    ..get('/', (_) => Response.ok())
    ..get('/user/:id', getUser)
    ..post('/user', (_) => Response.ok())
    ..get('/serialization', serialize)
    ..post('/deserialization', deserialize)
    ..post('/upload', upload);

  // Relic prints rejected headers before routing. Each isolate needs its own zone.
  await runZoned(
    () => app.run(
      () => NativeAdapter.bind(
        InternetAddress.anyIPv4,
        port: 3000,
        group: 'benchmark/$pid',
        options: NativeOptions(reactorCapacity: Platform.numberOfProcessors),
      ),
    ),
    zoneSpecification: ZoneSpecification(print: (_, _, _, _) {}),
  );
}

Response getUser(Request request) =>
    _json(benchmark.user(request.rawPathParameters[#id]!));

Response serialize(Request request) =>
    _json(benchmark.serializeQuery(request.target.queryParametersAll));

Future<Response> deserialize(Request request) async {
  final type = request.headers.contentType?.mimeType;
  if (!benchmark.isJson(type?.toHeaderValue())) {
    return Response(HttpStatus.unsupportedMediaType);
  }
  if (request.target.query.isNotEmpty) return Response.badRequest();

  try {
    final data = jsonDecode(await request.readAsString());
    return _json(benchmark.deserialize(data));
  } on FormatException {
    return Response.badRequest();
  }
}

Future<Response> upload(Request request) async {
  final type = request.headers.contentType;
  if (type == null || type.mimeType != MimeType.multipartFormData) {
    return Response(HttpStatus.unsupportedMediaType);
  }
  if (request.isEmpty || !benchmark.validBoundary(type.parameter('boundary'))) {
    return Response.badRequest();
  }

  benchmark.Upload? result;
  try {
    await for (final part in request.multipart()) {
      switch (part) {
        case MultipartFilePart(name: 'file', hasEmptyFilename: false):
          if (result != null) return Response.badRequest();
          result = await benchmark.Upload.fromStream(part.body.read());
        case MultipartFieldPart(name: 'file') || MultipartOtherPart():
          return Response.badRequest();
        default:
          await part.discard();
      }
    }
  } on FormException catch (error) {
    return Response(error.statusCode);
  }
  return _json(result);
}

Response _json(Object? data) => data == null
    ? Response.badRequest()
    : Response.ok(
        body: Body.fromString(jsonEncode(data), mimeType: MimeType.json),
      );
