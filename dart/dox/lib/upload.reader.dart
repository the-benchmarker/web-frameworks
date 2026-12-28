import 'package:dox_core/dox_core.dart';

/// Reads the one uploaded `file` of a multipart request.
@Inject()
class UploadReader {
  /// The boundary characters of RFC 2046, section 5.1.1.
  static final RegExp _boundary = RegExp(
    r"^[0-9A-Za-z'()+_,./:=? -]{0,69}[0-9A-Za-z'()+_,./:=?-]$",
  );

  /// Throws a 400 when there is no file, more than one file, or a text field
  /// with the name `file`. A file input with no selected file does not count.
  RequestFile read(DoxRequest req) {
    if (!_boundary.hasMatch(req.contentType?.parameters['boundary'] ?? '')) {
      throw BadRequestException();
    }
    RequestBody body = req.requestBody;
    List<Object> files = <Object>[
      for (MapEntry<String, Object> part
          in body.parts ?? const <MapEntry<String, Object>>[])
        if (part.key == 'file' && !body.isUnselectedFile(part)) part.value,
    ];
    Object? file = files.singleOrNull;
    if (file is! RequestFile) throw BadRequestException();
    return file;
  }
}
