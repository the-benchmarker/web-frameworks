import 'package:crypto/crypto.dart';

/// The v2 upload response, computed in one pass over the file.
final class Upload {
  Upload._(this.firstByte, this.lastByte, Digest digest)
    : checksum = digest.toString();

  final int? firstByte;
  final int? lastByte;
  final String checksum;

  factory Upload.fromBytes(List<int> bytes) =>
      Upload._(bytes.firstOrNull, bytes.lastOrNull, sha256.convert(bytes));

  static Future<Upload> fromStream(Stream<List<int>> bytes) async {
    int? first;
    int? last;
    final chunks = bytes.map((chunk) {
      if (chunk.isNotEmpty) {
        first ??= chunk.first;
        last = chunk.last;
      }
      return chunk;
    });
    final digest = await sha256.bind(chunks).single;
    return Upload._(first, last, digest);
  }

  Map<String, Object?> toJson() => {
    'first_byte': firstByte,
    'last_byte': lastByte,
    'checksum': checksum,
  };
}
