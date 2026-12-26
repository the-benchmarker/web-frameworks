import 'dart:async';
import 'dart:convert';
import 'dart:io' as io;
import 'dart:typed_data';

import 'package:jet_server/jet_server.dart'
    show HttpRequest, RequestHandler, findHeadersEnd, parseHttpRequest;

/// Dart IO fallback for platforms without Jet Server's native shared listener.
Future<void> serveDartIo(RequestHandler handler) async {
  final server = await io.HttpServer.bind(io.InternetAddress.anyIPv4, 3000);
  server.autoCompress = false;
  await for (final request in server) {
    await _handle(request, handler);
  }
}

Future<void> _handle(io.HttpRequest request, RequestHandler handler) async {
  try {
    final body = await _readBody(request);
    final response = handler(_toJetRequest(request, body));
    await _writeResponse(request, response);
  } on _RequestTooLarge {
    request.response
      ..statusCode = io.HttpStatus.requestEntityTooLarge
      ..persistentConnection = false;
    await request.response.close();
  } catch (_) {
    try {
      request.response
        ..statusCode = io.HttpStatus.internalServerError
        ..persistentConnection = false;
      await request.response.close();
    } catch (_) {
      // The response may already have started.
    }
  }
}

Future<Uint8List> _readBody(io.HttpRequest request) async {
  final body = BytesBuilder(copy: false);
  await for (final chunk in request) {
    if (body.length + chunk.length > 10 * 1024 * 1024) {
      throw const _RequestTooLarge();
    }
    body.add(chunk);
  }
  return body.takeBytes();
}

HttpRequest _toJetRequest(io.HttpRequest request, Uint8List body) {
  final path =
      request.uri.path + (request.uri.hasQuery ? '?${request.uri.query}' : '');
  final headers = StringBuffer()
    ..write('${request.method} $path HTTP/${request.protocolVersion}\r\n');
  var hasConnectionHeader = false;
  var hadContentLength = false;
  request.headers.forEach((name, values) {
    final lowerName = name.toLowerCase();
    if (lowerName == 'content-length') {
      hadContentLength = true;
      return;
    }
    if (lowerName == 'transfer-encoding') return;
    if (lowerName == 'connection') hasConnectionHeader = true;
    for (final value in values) {
      headers.write('$name: $value\r\n');
    }
  });
  if (body.isNotEmpty || hadContentLength) {
    headers.write('Content-Length: ${body.length}\r\n');
  }
  if (!hasConnectionHeader) {
    headers.write(
      'Connection: ${request.persistentConnection ? 'keep-alive' : 'close'}'
      '\r\n',
    );
  }
  headers.write('\r\n');
  final headerBytes = latin1.encode(headers.toString());
  final bytes = Uint8List(headerBytes.length + body.length)
    ..setRange(0, headerBytes.length, headerBytes)
    ..setRange(headerBytes.length, headerBytes.length + body.length, body);
  return parseHttpRequest(bytes, bytes.length);
}

Future<void> _writeResponse(
  io.HttpRequest request,
  Uint8List wireResponse,
) async {
  final response = request.response;
  final headerEnd = findHeadersEnd(wireResponse, 0, wireResponse.length);
  if (headerEnd < 0) throw const FormatException('Invalid HTTP response.');
  final headerText = latin1.decode(wireResponse.sublist(0, headerEnd));
  final lines = headerText.substring(0, headerText.length - 4).split('\r\n');
  final status = lines.first.split(' ');
  if (status.length < 2) throw const FormatException('Invalid status line.');
  response.statusCode = int.parse(status[1]);
  var persistentConnection = request.persistentConnection;
  for (final line in lines.skip(1)) {
    final colon = line.indexOf(':');
    if (colon < 1) throw const FormatException('Invalid response header.');
    final name = line.substring(0, colon).trim();
    final value = line.substring(colon + 1).trim();
    switch (name.toLowerCase()) {
      case 'connection':
        if (value
            .toLowerCase()
            .split(',')
            .any((token) => token.trim() == 'close')) {
          persistentConnection = false;
        }
        break;
      case 'content-length':
      case 'transfer-encoding':
        break;
      case 'date':
        response.headers.set(name, value);
        break;
      default:
        response.headers.add(name, value);
    }
  }
  response.persistentConnection = persistentConnection;
  final body = Uint8List.sublistView(wireResponse, headerEnd);
  response.contentLength = body.length;
  if (request.method != 'HEAD' && body.isNotEmpty) response.add(body);
  await response.close();
}

final class _RequestTooLarge implements Exception {
  const _RequestTooLarge();
}
