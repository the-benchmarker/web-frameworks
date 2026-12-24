import 'dart:math';
import 'package:dox_core/dox_core.dart';
import 'contract.dart';

Future<void> handle(DoxRequest req, String route, [String id = '']) async {
  final raw = req.httpRequest;
  final r = evaluate(route, id: id, uri: req.uri, type: raw.headers.value('content-type'),
      body: route == 'deserialize' || route == 'upload' ? await readBody(raw) : const []);
  req.takeOverResponse();
  final res = raw.response;
  res.statusCode = r.status;
  if (r.type != null) res.headers.set('content-type', r.type!);
  res.add(r.body);
  await res.close();
}
class AppRouter extends Router {
  @override
  void register() {
    Route.get('/', (DoxRequest r) => handle(r, 'empty'));
    Route.get('/user/{id}', (DoxRequest r) => handle(r, 'user', r.pathParams['id']!));
    Route.post('/user', (DoxRequest r) => handle(r, 'empty'));
    Route.get('/serialization', (DoxRequest r) => handle(r, 'serialize'));
    Route.post('/deserialization', (DoxRequest r) => handle(r, 'deserialize'));
    Route.post('/upload', (DoxRequest r) => handle(r, 'upload'));
  }
}
Future<void> main() async {
  final random = Random.secure();
  final key = List.generate(32, (_) => random.nextInt(256).toRadixString(16).padLeft(2, '0')).join();
  Dox().initialize(AppConfig(appKey: key, serverPort: 3000, routers: <Router>[AppRouter()],
      logger: LoggerConfig(enabled: false)));
  await Dox().startServer();
}
