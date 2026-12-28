import 'package:benchmark/benchmark.dart' as benchmark;
import 'package:dox_app/benchmark.dto.dart';
import 'package:dox_core/dox_core.dart';

@Inject()
class BenchmarkService {
  List<SeedView> repeatSeed(String seed) =>
      List.generate(benchmark.itemCount, (_) => SeedView(seed: seed));

  ChecksumView sumIds(List<Item> items) {
    final checksum = items.fold<int>(0, (sum, item) => sum + item.id);
    return ChecksumView(count: items.length, checksum: checksum);
  }

  Future<UploadView> inspect(RequestFile file) async {
    final upload = await benchmark.Upload.fromStream(file.stream());
    return UploadView(
      firstByte: upload.firstByte,
      lastByte: upload.lastByte,
      checksum: upload.checksum,
    );
  }
}
