import 'dart:io';

import 'package:dox_core/dox_core.dart';

/// The contract wants 400 for input that is not valid. Dox sends 422 for a
/// DTO, and 500 for a `Content-Type` header that can not be parsed.
class AppExceptionHandler extends ExceptionHandler {
  const AppExceptionHandler();

  @override
  dynamic render(Object error, HttpRequest req) {
    if (error is ValidationException) {
      return super.render(BadRequestException(message: error.message), req);
    }
    if (error is HttpException) return BadRequestException();
    return super.render(error, req);
  }
}
