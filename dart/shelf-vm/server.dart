import 'package:shelf/shelf.dart';
import 'package:shelf/shelf_io.dart' as shelf_io;
import 'package:shelf_router/shelf_router.dart';
import 'cluster.dart';
import 'contract.dart';

Future<Response> handle(Request request, String route, [String id = '']) async {
  final r = evaluate(route, id: id, uri: request.requestedUri,
      type: request.headers['content-type'],
      body: route == 'deserialize' || route == 'upload' ? await readBody(request.read()) : const []);
  return Response(r.status, body: r.body, headers: {if (r.type != null) 'content-type': r.type!});
}
Future<void> main() => runWorkers(startServer);
Future<void> startServer() async {
  final app = Router()
    ..get('/', (Request r) => handle(r, 'empty'))
    ..get('/user/<user>', (Request r, String user) => handle(r, 'user', user))
    ..post('/user', (Request r) => handle(r, 'empty'))
    ..get('/serialization', (Request r) => handle(r, 'serialize'))
    ..post('/deserialization', (Request r) => handle(r, 'deserialize'))
    ..post('/upload', (Request r) => handle(r, 'upload'));
  await shelf_io.serve(app, '0.0.0.0', 3000, shared: true);
}
