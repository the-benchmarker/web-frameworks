import 'dart:io' show HeaderValue, HttpException;

import 'package:mime/mime.dart' show MimeMultipart;

import 'upload.dart';

// RFC 2046 §5.1.1 permits spaces inside a boundary and requires a
// non-space final character.
final _boundary = RegExp(r"^[0-9A-Za-z'()+_,./:=? -]{1,70}$");

bool validBoundary(String? boundary) =>
    boundary != null && _boundary.hasMatch(boundary) && !boundary.endsWith(' ');

Map<String, String?>? formParameters(String? header) {
  if (header == null) return null;
  try {
    final disposition = HeaderValue.parse(header);
    if (disposition.value.toLowerCase() != 'form-data') return null;
    final fields = disposition.parameters;
    return fields['name'] == null ? null : fields;
  } on HttpException {
    return null;
  }
}

/// Read the whole form, including parts after a duplicate or malformed file.
Future<Upload?> uploadForm(Stream<MimeMultipart> parts) async {
  Upload? file;
  var valid = true;

  Future<void> readPart(MimeMultipart part) async {
    final fields = formParameters(part.headers['content-disposition']);
    if (fields == null) {
      valid = false;
    } else if (fields['name'] == 'file' && fields['filename'] != '') {
      if (fields['filename'] != null && file == null) {
        file = await Upload.fromStream(part);
        return;
      }
      valid = false;
    }
    await part.drain<void>();
  }

  // On truncation package:mime reports an error on the outer stream and
  // never closes the current part. Wait only once its boundary has arrived.
  Future<void>? pending;
  await for (final part in parts) {
    if (pending != null) await pending;
    pending = readPart(part);
  }
  if (pending != null) await pending;
  return valid ? file : null;
}
