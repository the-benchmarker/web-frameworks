import 'dart:io';
import 'dart:isolate';
import 'package:stream/stream.dart';
import 'contract.dart';

Future<void> handle(HttpConnect c, String route, [String id = '']) async {
  final req = c.request, res = c.response;
  final r = evaluate(route, id: id, uri: req.uri, type: req.headers.value('content-type'),
      body: route == 'deserialize' || route == 'upload' ? await readBody(req) : const []);
  res.statusCode = r.status;
  if (r.type != null) res.headers.set('content-type', r.type!);
  res.add(r.body);
}
final uriMapping = <String, dynamic>{
  'get:/': (HttpConnect c) => handle(c, 'empty'),
  'get:/user/(?<id>[^/]+)': (HttpConnect c) => handle(c, 'user', Uri.decodeComponent(DefaultRouter.getNamedGroup(c, 'id'))),
  'post:/user': (HttpConnect c) => handle(c, 'empty'),
  'get:/serialization': (HttpConnect c) => handle(c, 'serialize'),
  'post:/deserialization': (HttpConnect c) => handle(c, 'deserialize'),
  'post:/upload': (HttpConnect c) => handle(c, 'upload'),
};
Future<void> runServer([Object? _]) async {
  await StreamServer(uriMapping: uriMapping).start(address: InternetAddress.anyIPv4, port: 3000, shared: true);
}
Future<void> main() async {
  for (int i = Platform.numberOfProcessors - 1; i > 0; i--) { await Isolate.spawn(runServer, null); }
  await runServer();
}
