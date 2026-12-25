import 'dart:io';
import 'package:relic/relic.dart';
import 'package:relic_native/relic_native.dart';
import 'dart:convert';
import 'contract.dart';

Future<Response> handle(Request req, String route, [String id = '']) async {
  final types = req.headers.toMap()['content-type'];
  final r = evaluate(route, id: id, uri: req.url, type: types?.first,
      body: route == 'deserialize' || route == 'upload' ? await readBody(req.read()) : const []);
  return Response(r.status, body: r.type == null ? Body.empty() :
      Body.fromString(utf8.decode(r.body), mimeType: MimeType.json));
}
Future<void> main() async {
  final app = RelicApp()
    ..get('/', (Request r) => handle(r, 'empty'))
    ..get('/user/:user', (Request r) => handle(r, 'user', r.rawPathParameters[#user]!))
    ..post('/user', (Request r) => handle(r, 'empty'))
    ..get('/serialization', (Request r) => handle(r, 'serialize'))
    ..post('/deserialization', (Request r) => handle(r, 'deserialize'))
    ..post('/upload', (Request r) => handle(r, 'upload'));
  await app.serveNative(address: InternetAddress.anyIPv4, port: 3000, noOfIsolates: Platform.numberOfProcessors);
}
