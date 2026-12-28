import 'dart:io' show HttpStatus;

import 'package:benchmark/benchmark.dart' as benchmark;
import 'package:dox_core/dox_core.dart';

class ContentTypeMiddleware implements IDoxMiddleware {
  ContentTypeMiddleware.json() : _accepts = benchmark.isJson;
  ContentTypeMiddleware.multipart()
    : _accepts = ((type) => type == 'multipart/form-data');

  final bool Function(String?) _accepts;

  @override
  DoxRequest handle(covariant DoxRequest req) {
    if (!_accepts(req.contentType?.mimeType)) {
      throw UnsupportedMediaTypeException();
    }
    return req;
  }

  // Dox parses multipart before middleware runs. The JSON route must still
  // answer 415 if that parser rejects a malformed multipart request.
  static DoxResponse? renderNotJson(Object error, DoxRequest req) {
    if (error is! BadRequestException ||
        benchmark.isJson(req.contentType?.mimeType)) {
      return null;
    }
    return DoxResponse(UnsupportedMediaTypeException().toResponse())
        .statusCode(HttpStatus.unsupportedMediaType);
  }
}
