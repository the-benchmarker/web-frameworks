import 'dart:convert';
import 'dart:io' show Platform;
import 'dart:isolate';
import 'dart:typed_data';
import 'package:jet_server/jet_server.dart' show HttpRequest, JetServer;
import 'contract.dart';

Uint8List handleRequest(HttpRequest req) {
  String slice(dynamic s) => latin1.decode(req.buffer.sublist(s.start, s.start + s.len));
  final method = slice(req.method);
  final target = Uri.parse(slice(req.path));
  final path = target.path;
  String route = 'missing', id = '';
  if (method == 'GET' && path == '/') route = 'empty';
  if (method == 'POST' && path == '/user') route = 'empty';
  if (method == 'GET' && path.startsWith('/user/')) { route = 'user'; id = Uri.decodeComponent(path.substring(6)); }
  if (method == 'GET' && path == '/serialization') route = 'serialize';
  if (method == 'POST' && path == '/deserialization') route = 'deserialize';
  if (method == 'POST' && path == '/upload') route = 'upload';
  final contentType = slice(req.header('content-type'));
  int start = req.version.start + req.version.len;
  while (start + 3 < req.length && !(req.buffer[start] == 13 && req.buffer[start+1] == 10 &&
      req.buffer[start+2] == 13 && req.buffer[start+3] == 10)) { start++; }
  start += 4;
  final body = start <= req.length ? Uint8List.sublistView(req.buffer, start, req.length) : const <int>[];
  final reply = evaluate(route, id: id, uri: target, type: contentType, body: body);
  final reason = {200:'OK', 400:'Bad Request', 404:'Not Found', 415:'Unsupported Media Type'}[reply.status] ?? 'Error';
  final headers = 'HTTP/1.1 ${reply.status} $reason\r\nContent-Length: ${reply.body.length}\r\n'
      'Connection: ${req.keepAlive ? 'keep-alive' : 'close'}\r\n'
      '${reply.type == null ? '' : 'Content-Type: ${reply.type}\r\n'}\r\n';
  return Uint8List.fromList([...latin1.encode(headers), ...reply.body]);
}
void main() {
  for (var i = 0; i < Platform.numberOfProcessors - 1; i++) {
    Isolate.spawn((_) => startServer(), null);
  }
  startServer();
}

void startServer() {
  JetServer(handler: handleRequest, port: 3000, reusePort: true).serve();
}
