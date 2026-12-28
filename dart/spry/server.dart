import 'dart:io' show ContentType, HttpDate, HttpException, HttpStatus;

import 'package:benchmark/benchmark.dart' as benchmark;
import 'package:benchmark/cluster.dart';
import 'package:spry/osrv.dart' show Server;
import 'package:spry/osrv/dart.dart' show serve;
import 'package:spry/spry.dart';

Future<void> main() => runWorkers(startServer);

Future<void> startServer() async {
  final app = Spry(
    routes: {
      '/': {HttpMethod.get: (_) => Response()},
      '/user/:id': {HttpMethod.get: getUser},
      '/user': {HttpMethod.post: (_) => Response()},
      '/serialization': {HttpMethod.get: serialize},
      '/deserialization': {HttpMethod.post: deserialize},
      '/upload': {HttpMethod.post: upload},
    },
  );

  final runtime = await serve(
    Server(
      fetch: (request, context) async {
        final response = await app.fetch(request, context);
        response.headers.set('date', HttpDate.format(DateTime.now().toUtc()));
        return response;
      },
    ),
    host: '0.0.0.0',
    port: 3000,
    shared: true,
  );
  await runtime.closed;
}

Response getUser(Event event) =>
    _json(benchmark.user(event.params.required('id')));

Response serialize(Event event) => _json(benchmark.serialize(event.url));

Future<Response> deserialize(Event event) async {
  try {
    if (!benchmark.isJson(_contentType(event)?.mimeType)) {
      return _error(HttpStatus.unsupportedMediaType);
    }
    if (event.url.query.isNotEmpty) return _error(HttpStatus.badRequest);

    final data = await event.request.json<Object?>();
    return _json(benchmark.deserialize(data));
  } on HttpException {
    return _error(HttpStatus.badRequest);
  } on FormatException {
    return _error(HttpStatus.badRequest);
  }
}

Future<Response> upload(Event event) async {
  try {
    final type = _contentType(event);
    if (type == null || type.mimeType != 'multipart/form-data') {
      return _error(HttpStatus.unsupportedMediaType);
    }
    if (!benchmark.validBoundary(type.parameters['boundary'])) {
      return _error(HttpStatus.badRequest);
    }

    final form = await event.request.formData();
    File? file;
    for (final field in form.getAll('file')) {
      switch (field) {
        case File(name: ''):
          continue;
        case File selected when file == null:
          file = selected;
        default:
          return _error(HttpStatus.badRequest);
      }
    }
    if (file == null) return _error(HttpStatus.badRequest);
    return _json(await benchmark.Upload.fromStream(file.stream()));
  } on FormatException {
    return _error(HttpStatus.badRequest);
  } on HttpException {
    return _error(HttpStatus.badRequest);
  }
}

ContentType? _contentType(Event event) {
  final value = event.headers.get('content-type');
  return value == null ? null : ContentType.parse(value);
}

Response _error(int status) => Response(null, ResponseInit(status: status));

Response _json(Object? data) =>
    data == null ? _error(HttpStatus.badRequest) : Response.json(data);
