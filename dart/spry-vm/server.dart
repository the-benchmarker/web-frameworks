import 'dart:io';
import 'dart:isolate';
import 'package:spry/osrv.dart' show Server;
import 'package:spry/osrv/dart.dart' show serve;
import 'package:spry/spry.dart' show HttpMethod, Response, ResponseInit, Event, Spry;
import 'contract.dart';

Future<Response> handle(Event event, String route, [String id = '']) async {
  final request = event.request;
  final r = evaluate(route, id: id, uri: event.url, type: request.headers.get('content-type'),
      body: route == 'deserialize' || route == 'upload' ? await request.bytes() : const []);
  return Response(r.body, ResponseInit(status: r.status,
      headers: {if (r.type != null) 'content-type': r.type!}));
}
final app = Spry(routes: {
  '/': {HttpMethod.get: (e) => handle(e, 'empty')},
  '/user': {HttpMethod.post: (e) => handle(e, 'empty')},
  '/user/:name': {HttpMethod.get: (e) => handle(e, 'user', e.params.required('name'))},
  '/serialization': {HttpMethod.get: (e) => handle(e, 'serialize')},
  '/deserialization': {HttpMethod.post: (e) => handle(e, 'deserialize')},
  '/upload': {HttpMethod.post: (e) => handle(e, 'upload')},
});
Future<void> runServer([Object? _]) async {
  final runtime = await serve(Server(fetch: app.fetch), host: '0.0.0.0', port: 3000, shared: true);
  await runtime.closed;
}
Future<void> main() async {
  for (int i = Platform.numberOfProcessors - 1; i > 0; i--) { await Isolate.spawn(runServer, null); }
  await runServer();
}
