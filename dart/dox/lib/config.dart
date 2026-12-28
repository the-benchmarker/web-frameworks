import 'package:dox_app/exception_handler.dart';
import 'package:dox_app/generated/container.g.dart';
import 'package:dox_app/generated/dtos.g.dart';
import 'package:dox_core/dox_core.dart';

AppConfig appConfig = AppConfig(
  // Dox needs a key of 32 characters. No route here uses it.
  appKey: 'benchmarkbenchmarkbenchmark12345',
  serverPort: 3000,
  container: registerContainer,
  dtos: dtos,
  exceptionHandler: const AppExceptionHandler(),
  logger: LoggerConfig(enabled: false),
  compress: false,
);
