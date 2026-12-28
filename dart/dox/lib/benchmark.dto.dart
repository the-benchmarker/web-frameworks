import 'package:benchmark/benchmark.dart' as benchmark;
import 'package:dox_core/dox_core.dart';

part 'benchmark.dto.g.dart';

/// The query of `GET /serialization`.
@Dto(source: Source.query)
class SerializationQuery {
  @Regex(r'[a-z]{8}')
  final String seed;

  const SerializationQuery({required this.seed});

  static const DtoSchema<SerializationQuery> schema = $SerializationQueryDto;
}

/// The body of `POST /deserialization`.
@Dto()
class ItemList {
  @MinItems(benchmark.itemCount)
  @MaxItems(benchmark.itemCount)
  final List<Item> items;

  const ItemList({required this.items});

  static const DtoSchema<ItemList> schema = $ItemListDto;
}

@Dto()
class Item {
  @Min(0)
  @Max(benchmark.maxItemId)
  final int id;

  const Item({required this.id});

  static const DtoSchema<Item> schema = $ItemDto;
}

@Dto()
class UserView {
  final String id;

  const UserView({required this.id});

  static const DtoSchema<UserView> schema = $UserViewDto;
}

@Dto()
class SeedView {
  final String seed;

  const SeedView({required this.seed});

  static const DtoSchema<SeedView> schema = $SeedViewDto;
}

@Dto()
class ChecksumView {
  final int count;
  final int checksum;

  const ChecksumView({required this.count, required this.checksum});

  static const DtoSchema<ChecksumView> schema = $ChecksumViewDto;
}

@Dto()
class UploadView {
  final int? firstByte;
  final int? lastByte;
  final String checksum;

  const UploadView({this.firstByte, this.lastByte, required this.checksum});

  static const DtoSchema<UploadView> schema = $UploadViewDto;
}
