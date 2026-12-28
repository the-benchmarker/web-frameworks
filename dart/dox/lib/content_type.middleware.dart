import 'package:dox_core/dox_core.dart';

/// Answers 415 when the media type of the body does not match.
class ContentTypeMiddleware implements IDoxMiddleware {
  ContentTypeMiddleware.json() : _allowed = _json;

  ContentTypeMiddleware.multipart()
    : _allowed = RegExp(r'^multipart/form-data$');

  static final RegExp _json = RegExp(
    r'^(application/json|text/x-json|application/jsonrequest|[^/]+/.+\+json)$',
  );

  final RegExp _allowed;

  /// Dox reads a multipart body before the middleware. A malformed one on a
  /// JSON route must be a 415 too, not a 400.
  static DoxResponse? renderNotJson(Object error, DoxRequest req) {
    if (error is! BadRequestException ||
        _json.hasMatch(req.contentType?.mimeType ?? '')) {
      return null;
    }
    return DoxResponse(UnsupportedMediaTypeException().toResponse())
        .statusCode(415);
  }

  @override
  dynamic handle(covariant DoxRequest req) {
    if (!_allowed.hasMatch(req.contentType?.mimeType ?? '')) {
      throw UnsupportedMediaTypeException();
    }
    return req;
  }
}
