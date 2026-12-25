import 'dart:convert';
import 'dart:io';
import 'dart:typed_data';
import 'package:crypto/crypto.dart';

class Reply {
  final int status;
  final List<int> body;
  final String? type;
  const Reply(this.status, [this.body = const [], this.type]);
}

Reply jsonReply(Object value) =>
    Reply(200, utf8.encode(jsonEncode(value)), 'application/json');

String media(String? type) => (type ?? '').split(';').first.trim().toLowerCase();
bool jsonType(String? type) {
  final m = media(type);
  return m == 'application/json' || m == 'text/x-json' ||
      m == 'application/jsonrequest' || (m.contains('/') && m.endsWith('+json'));
}
bool validId(String id) => id.length == 8 && RegExp(r'^[0-9]{8}$').hasMatch(id);

Reply evaluate(String route, {String id = '', Uri? uri, String? type, List<int> body = const []}) {
  try {
    switch (route) {
      case 'empty': return const Reply(200);
      case 'user': return validId(id) ? jsonReply({'id': id}) : const Reply(400);
      case 'serialize':
        final values = uri?.queryParametersAll ?? {};
        final seeds = values['seed'];
        if (values.length != 1 || seeds == null || seeds.length != 1 ||
            seeds.first.length != 8 || !RegExp(r'^[a-z]{8}$').hasMatch(seeds.first)) return const Reply(400);
        return jsonReply(List.generate(100, (_) => {'seed': seeds.first}));
      case 'deserialize':
        if (!jsonType(type)) return const Reply(415);
        if (uri?.hasQuery == true && uri!.query.isNotEmpty) return const Reply(400);
        final data = jsonDecode(utf8.decode(body));
        if (data is! Map || data['items'] is! List || data['items'].length != 100) return const Reply(400);
        int checksum = 0;
        for (final item in data['items']) {
          if (item is! Map) return const Reply(400);
          final id = item['id'];
          if (id is! num || !id.isFinite || id < 0 || id > 1000000 || id != id.toInt()) return const Reply(400);
          checksum += id.toInt();
        }
        return jsonReply({'count': 100, 'checksum': checksum});
      case 'upload':
        if (media(type) != 'multipart/form-data') return const Reply(415);
        final boundary = ContentType.parse(type!).parameters['boundary'];
        if (boundary == null || boundary.isEmpty || boundary.length > 70 || boundary.endsWith(' ') ||
            !RegExp(r"^[0-9A-Za-z'()+_,./:=? -]+$").hasMatch(boundary)) return const Reply(400);
        final text = latin1.decode(body);
        final delimiter = '--' + boundary;
        int pos = text.indexOf(delimiter);
        if (pos < 0) return const Reply(400);
        List<int>? file;
        String? parameter(String headers, String key) {
          final match = RegExp('(?:^|;)\\s*' + key + r'\s*=\s*(?:"((?:\\.|[^"])*)"|([^;\s]+))',
              caseSensitive: false).firstMatch(headers);
          return match?.group(1)?.replaceAllMapped(RegExp(r'\\(.)'), (m) => m[1]!) ?? match?.group(2);
        }
        while (true) {
          pos += delimiter.length;
          if (text.startsWith('--', pos)) break;
          if (!text.startsWith('\r\n', pos)) return const Reply(400);
          final headerEnd = text.indexOf('\r\n\r\n', pos + 2);
          if (headerEnd < 0) return const Reply(400);
          final headers = text.substring(pos + 2, headerEnd);
          final disposition = RegExp(r'^content-disposition\s*:\s*([^\r\n]+)', multiLine: true, caseSensitive: false)
              .firstMatch(headers)?.group(1);
          if (disposition == null) return const Reply(400);
          final start = headerEnd + 4;
          int end = start;
          while (true) {
            end = text.indexOf('\r\n' + delimiter, end);
            if (end < 0) return const Reply(400);
            final after = end + 2 + delimiter.length;
            if (text.startsWith('--', after) || text.startsWith('\r\n', after)) break;
            end++;
          }
          if (parameter(disposition, 'name') == 'file') {
            final filename = parameter(disposition, 'filename');
            if (filename == null) return const Reply(400);
            if (filename.isNotEmpty) {
              if (file != null) return const Reply(400);
              file = body.sublist(start, end);
            }
          }
          pos = end + 2;
        }
        if (file == null) return const Reply(400);
        return jsonReply({'first_byte': file.isEmpty ? null : file.first,
          'last_byte': file.isEmpty ? null : file.last, 'checksum': sha256.convert(file).toString()});
      default: return const Reply(404);
    }
  } catch (_) { return const Reply(400); }
}

Future<List<int>> readBody(Stream<List<int>>? stream) async {
  final bytes = BytesBuilder(copy: false);
  if (stream != null) await for (final chunk in stream) { bytes.add(chunk); }
  return bytes.takeBytes();
}
