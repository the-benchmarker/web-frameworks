import 'package:benchmark/benchmark.dart' as benchmark;
import 'package:dox_core/dox_core.dart';

@Inject()
class UploadReader {
  RequestFile read(DoxRequest req) {
    if (!benchmark.validBoundary(req.contentType?.parameters['boundary'])) {
      throw BadRequestException();
    }

    // Ignore unselected file inputs. A text field named file still counts.
    final body = req.requestBody;
    final file = body.parts
        ?.where((part) => part.key == 'file' && !body.isUnselectedFile(part))
        .singleOrNull
        ?.value;
    if (file is! RequestFile) throw BadRequestException();
    return file;
  }
}
