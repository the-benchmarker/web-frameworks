import 'dart:typed_data';

import 'package:crypto/crypto.dart';
import 'package:dox_app/benchmark.dto.dart';
import 'package:dox_core/dox_core.dart';

@Inject()
class BenchmarkService {
  List<SeedView> repeatSeed(String seed) {
    return <SeedView>[for (int i = 0; i < 100; i++) SeedView(seed: seed)];
  }

  ChecksumView sumIds(List<Item> items) {
    int checksum = 0;
    for (Item item in items) {
      checksum += item.id;
    }
    return ChecksumView(count: items.length, checksum: checksum);
  }

  Future<UploadView> inspect(RequestFile file) async {
    Uint8List bytes = await file.bytes;
    return UploadView(
      firstByte: bytes.firstOrNull,
      lastByte: bytes.lastOrNull,
      checksum: sha256.convert(bytes).toString(),
    );
  }
}
