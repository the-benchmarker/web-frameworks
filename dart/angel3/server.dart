import 'dart:io';
import 'dart:isolate';
import 'package:angel3_framework/angel3_framework.dart';
import 'package:angel3_framework/http.dart';
import 'package:logging/logging.dart';
import 'contract.dart';

Future<void> handle(RequestContext req, ResponseContext res, String route, [String id = '']) async {
  final r = evaluate(route, id: id, uri: req.uri, type: req.headers?.value('content-type'),
      body: route == 'deserialize' || route == 'upload' ? await readBody(req.body) : const []);
  res.statusCode = r.status;
  if (r.type != null) res.headers['content-type'] = r.type!;
  await res.addStream(Stream.value(r.body));
  await res.close();
}
Future<void> runServer([Object? _]) async {
  final app = Angel(environment: const AngelEnvironment('production'), logger: Logger.detached('angel'));
  app.get('/', (req, res) => handle(req, res, 'empty'));
  app.get('/user/:id', (req, res) => handle(req, res, 'user', req.params['id'].toString()));
  app.post('/user', (req, res) => handle(req, res, 'empty'));
  app.get('/serialization', (req, res) => handle(req, res, 'serialize'));
  app.post('/deserialization', (req, res) => handle(req, res, 'deserialize'));
  app.post('/upload', (req, res) => handle(req, res, 'upload'));
  await AngelHttp.custom(app, startShared, useZone: false).startServer(InternetAddress.anyIPv4, 3000);
}
Future<void> main() async {
  for (int i = Platform.numberOfProcessors - 1; i > 0; i--) { await Isolate.spawn(runServer, null); }
  await runServer();
}
