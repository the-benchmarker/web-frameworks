import 'dart:convert';
import 'dart:math';

import 'package:dox_app/exception_handler.dart';
import 'package:dox_app/generated/container.g.dart';
import 'package:dox_app/generated/dtos.g.dart';
import 'package:dox_core/dox_core.dart';

final appConfig = AppConfig(
  appKey: _appKey(),
  serverPort: 3000,
  container: registerContainer,
  dtos: dtos,
  exceptionHandler: const AppExceptionHandler(),
  logger: LoggerConfig(enabled: false),
  compress: false,
);

// Dox requires a 32-byte key. The benchmark has no persistent sessions.
String _appKey() {
  final random = Random.secure();
  return base64Url.encode(List.generate(24, (_) => random.nextInt(256)));
}
