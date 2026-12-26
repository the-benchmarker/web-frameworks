import 'dart:convert';
import 'dart:math';

import 'package:dox_core/dox_core.dart';

class AppRouter extends Router {
  @override
  void register() {
    Route.get('/', (DoxRequest _) => '');
    Route.get('/user/{id}', (String id) => id);
    Route.post('/user', (DoxRequest _) => '');
  }
}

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
