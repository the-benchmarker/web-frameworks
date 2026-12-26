import 'dart:io' show ContentType, HttpDate, HttpException, HttpStatus;

import 'routing.dart' as benchmark;
import 'cluster.dart';

import 'package:spry/osrv.dart' show Server;
import 'package:spry/osrv/dart.dart' show serve;
import 'package:spry/spry.dart';

Future<void> main() => runWorkers(startServer);

Future<void> startServer() async {
  final app = Spry(
    routes: {
      '/': {HttpMethod.get: index},
      '/user/:id': {HttpMethod.get: getUser},
      '/user': {HttpMethod.post: createUser},
      '/serialization': {HttpMethod.get: serialize},
      '/deserialization': {HttpMethod.post: deserialize},
      '/upload': {HttpMethod.post: upload},
    },
  );

  final runtime = await serve(
    Server(fetch: app.fetch),
    host: '0.0.0.0',
    port: 3000,
    shared: true,
  );
  await runtime.closed;
}

Response index(Event _) => _withDate(Response());

Response getUser(Event event) =>
    _json(benchmark.user(event.params.required('id')));

Response createUser(Event _) => _withDate(Response());

Response serialize(Event event) =>
    _json(benchmark.serialize(event.url.queryParametersAll));

Future<Response> deserialize(Event event) async {
  if (!benchmark.isJson(_contentType(event)?.mimeType)) {
    return _error(HttpStatus.unsupportedMediaType);
  }
  if (event.url.query.isNotEmpty) return _error(HttpStatus.badRequest);

  try {
    final data = await event.request.json<Object?>();
    return _json(benchmark.deserialize(data));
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
    return _json(await benchmark.upload(file.stream()));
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

Response _error(int status) =>
    _withDate(Response(null, ResponseInit(status: status)));

Response _json(Object? data) => data == null
    ? _error(HttpStatus.badRequest)
    : _withDate(Response.json(data));

Response _withDate(Response response) {
  response.headers.set('date', HttpDate.format(DateTime.now().toUtc()));
  return response;
}
