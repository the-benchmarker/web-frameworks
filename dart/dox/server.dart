import 'dart:convert';
import 'dart:io' show HttpStatus;
import 'dart:math';

import 'package:dox_core/dox_core.dart';

import 'routing.dart' as benchmark;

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
      compress: false,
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

DoxResponse serialize(DoxRequest request) {
  try {
    return _json(benchmark.serialize(request.uri.queryParametersAll));
  } on FormatException {
    return _error(HttpStatus.badRequest);
  }
}

DoxResponse deserialize(DoxRequest request) {
  if (!benchmark.isJson(request.contentType?.mimeType)) {
    return _error(HttpStatus.unsupportedMediaType);
  }
  if (request.uri.query.isNotEmpty) return _error(HttpStatus.badRequest);

  try {
    return _json(benchmark.deserialize(request.requestBody.json));
  } on FormatException {
    return _error(HttpStatus.badRequest);
  } on BadRequestException {
    return _error(HttpStatus.badRequest);
  }
}

Future<DoxResponse> upload(DoxRequest request) async {
  final type = request.contentType;
  if (type == null || type.mimeType.toLowerCase() != 'multipart/form-data') {
    return _error(HttpStatus.unsupportedMediaType);
  }
  if (!benchmark.validBoundary(type.parameters['boundary'])) {
    return _error(HttpStatus.badRequest);
  }

  final body = request.requestBody;
  final parts = body.parts;
  if (parts == null) return _error(HttpStatus.badRequest);

  RequestFile? file;
  for (final part in parts) {
    if (part.key != 'file' || body.isUnselectedFile(part)) continue;
    final value = part.value;
    if (value is! RequestFile || file != null) {
      return _error(HttpStatus.badRequest);
    }
    file = value;
  }
  if (file == null) return _error(HttpStatus.badRequest);

  return _json(await benchmark.upload(file.stream()));
}

DoxResponse _error(int status) => DoxResponse('').statusCode(status);

DoxResponse _json(Object? data) =>
    data == null ? _error(HttpStatus.badRequest) : DoxResponse(data);
