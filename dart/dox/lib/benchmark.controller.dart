import 'package:dox_app/benchmark.dto.dart';
import 'package:dox_app/benchmark.service.dart';
import 'package:dox_app/upload.reader.dart';
import 'package:dox_core/dox_core.dart';

@Inject()
class BenchmarkController {
  const BenchmarkController(this._service, this._uploads);

  final BenchmarkService _service;
  final UploadReader _uploads;

  String index(DoxRequest req) => '';

  UserView showUser(String id) => UserView(id: id);

  String createUser(DoxRequest req) => '';

  List<SeedView> serialization(DoxRequest req, SerializationQuery query) {
    // the DTO also takes a repeated `seed`, `seed[]` and other parameters
    Map<String, List<String>> all = req.uri.queryParametersAll;
    if (all.length != 1 || all['seed']?.length != 1) {
      throw BadRequestException();
    }
    return _service.repeatSeed(query.seed);
  }

  ChecksumView deserialization(DoxRequest req, ItemList body) {
    if (req.uri.query.isNotEmpty) throw BadRequestException();
    return _service.sumIds(body.items);
  }

  Future<UploadView> upload(DoxRequest req) {
    return _service.inspect(_uploads.read(req));
  }
}
