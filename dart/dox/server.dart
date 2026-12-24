import 'dart:convert';
import 'dart:io' show HttpStatus;
import 'dart:math';

import 'package:benchmark_v2/benchmark_v2.dart' as benchmark;
import 'package:dox_core/dox_core.dart';

Future<void> main() async {
  // Dox requires a 32-byte app key. The benchmark has no persistent sessions.
  final random = Random.secure();
  final key = base64Url.encode(List.generate(24, (_) => random.nextInt(256)));
  Dox().initialize(
    AppConfig(
      appKey: key,
      serverPort: 3000,
      routers: [AppRouter()],
      logger: LoggerConfig(enabled: false),
    ),
  );
  await Dox().startServer();
}

class AppRouter extends Router {
  @override
  void register() {
    Route.get('/', index);
    Route.get('/user/{id}', getUser);
    Route.post('/user', createUser);
    Route.get('/serialization', serialize);
    Route.post('/deserialization', deserialize);
    Route.post('/upload', upload);
  }
}

String index(DoxRequest _) => '';

DoxResponse getUser(String id) => _json(benchmark.user(id));

String createUser(DoxRequest _) => '';

DoxResponse serialize(DoxRequest request) =>
    _json(benchmark.serialize(request.uri.queryParametersAll));

DoxResponse deserialize(DoxRequest request) {
  if (!benchmark.isJson(request.contentType?.mimeType)) {
    return _error(HttpStatus.unsupportedMediaType);
  }
  if (request.uri.query.isNotEmpty) return _error(HttpStatus.badRequest);

  return _json(benchmark.deserialize(request.requestBody.json));
}

Future<DoxResponse> upload(DoxRequest request) async {
  final type = request.contentType;
  if (type == null || type.mimeType != 'multipart/form-data') {
    return _error(HttpStatus.unsupportedMediaType);
  }
  final parts = request.requestBody.parts;
  if (parts == null || !benchmark.validBoundary(type.parameters['boundary'])) {
    return _error(HttpStatus.badRequest);
  }

  RequestFile? file;
  for (final part in parts) {
    // Dox represents a file input with no selection as an empty string.
    if (part.key != 'file' || part.value == '') continue;
    final value = part.value;
    if (value is! RequestFile || file != null) {
      return _error(HttpStatus.badRequest);
    }
    file = value;
  }
  if (file == null) return _error(HttpStatus.badRequest);
  return DoxResponse(await benchmark.upload(file.stream()));
}

DoxResponse _error(int status) => DoxResponse('').statusCode(status);

DoxResponse _json(Object? data) =>
    data == null ? _error(HttpStatus.badRequest) : DoxResponse(data);
