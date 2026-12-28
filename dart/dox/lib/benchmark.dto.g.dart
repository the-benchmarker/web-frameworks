// GENERATED CODE - DO NOT MODIFY BY HAND

part of 'benchmark.dto.dart';

// **************************************************************************
// DoxDtoGenerator
// **************************************************************************

// ignore_for_file: type=lint

/// The checks, the converter and the JSON Schema of [SerializationQuery].
const DtoSchema<SerializationQuery> $SerializationQueryDto =
    _$SerializationQueryDto();

class _$SerializationQueryDto extends DtoSchema<SerializationQuery>
    implements JsonObjectWriter, JsonObjectReader {
  const _$SerializationQueryDto();

  static const Map<String, String> _messages = <String, String>{};

  static final RegExp _r0 = RegExp('^(?:[a-z]{8})\$');
  static final JsonKeys _jsonKeys = JsonKeys(const <String>['seed']);
  static final JsonRun _seedKey = JsonRun('{"seed":');
  static final JsonRun _end = JsonRun('}');

  @override
  Type get type => SerializationQuery;

  @override
  String get name => 'SerializationQuery';

  @override
  Source get source => Source.query;

  @override
  bool get usesRequiredWhen => false;

  @override
  SerializationQuery? convert(
    Object? input,
    DtoState state,
    List<Object> path,
  ) {
    if (input is! Map) {
      state.notObject(input, path, _messages);
      return null;
    }
    int issuesBefore = state.issues.length;
    // seed: String
    Object? seed = state.string(
      state.read(input, 'seed'),
      path,
      'seed',
      _messages,
    );
    if (seed == null || seed is Undefined)
      state.required(path, 'seed', _messages);
    if (state.issues.length != issuesBefore && !state.allErrors) return null;
    if (seed is String) {
      if (!(_r0.hasMatch(seed))) {
        state.fail(
          path,
          'seed',
          IssueCodes.regex,
          DefaultMessages.regex,
          seed,
          messages: _messages,
        );
      }
    }
    if (state.issues.length != issuesBefore) return null;
    return SerializationQuery(seed: seed as String);
  }

  @override
  SerializationQuery? readObject(JsonBodyReader $reader, DtoState state) {
    String? seed;
    int $p = $reader.here;
    int $last = 0;
    inOrder:
    {
      if ($reader.wordAt($p) == 0x203a226465657322) {
        $p += 8;
      } else if (($reader.wordAt($p) & 0xffffffffffffff) == 0x3a226465657322) {
        $p += 7;
      } else {
        break inOrder;
      }
      if ($reader.byteAt($p) == 0x22 && $reader.byteAt($p + 1) != 0x22) {
        seed = $reader.textAt($p + 1);
        $p = $reader.to;
      } else {
        $reader.here = $p;
        seed = _read0($reader, state);
        $p = $reader.here;
      }
      $last = 1;
      if ($reader.byteAt($p) != 0x7d) break inOrder;
      $reader.here = $p + 1;
      return _make($reader, state, seed);
    }
    return _readRest($reader, state, $last, $p, seed);
  }

  /// Reads the other keys, in any order. [$last] is the index
  /// of the key before [$p] plus 1.
  static SerializationQuery? _readRest(
    JsonBodyReader $reader,
    DtoState state,
    int $last,
    int $p,
    String? seed,
  ) {
    _$SerializationQueryDraft $o = _$SerializationQueryDraft()..seed = seed;
    JsonKeys $keys = _jsonKeys;
    $p = $last == 0 ? $reader.firstAt($p) : $reader.nextAt($p);
    loop:
    while ($p != 0) {
      switch ($keys.after($last)) {
        case 0:
          if (($reader.wordAt($p) & 0xffffffffffffff) == 0x3a226465657322) {
            int $at = $reader.spaceAt($p + 7);
            if ($reader.byteAt($at) == 0x22 &&
                $reader.byteAt($at + 1) != 0x22) {
              $o.seed = $reader.textAt($at + 1);
              $p = $reader.to;
              $last = 1;
              $p = $reader.nextAt($p);
              if ($p == 0) break loop;
              continue loop;
            }
          }
      }
      int $key = $reader.otherKey($keys, $last, $p);
      switch ($key) {
        case 0:
          $o.seed = _read0($reader, state);
        default:
          $reader.skip();
      }
      if ($key >= 0) $last = $key + 1;
      $p = $reader.nextAt($reader.here);
    }
    return _make($reader, state, $o.seed);
  }

  static String _read0(JsonBodyReader $reader, DtoState state) {
    const List<Object> path = <Object>[];
    Object? seed;
    seed = state.string($reader.string(), path, 'seed', _messages);
    if (seed == null || seed is Undefined) $reader.giveUp();

    return seed as String;
  }

  @pragma('vm:prefer-inline')
  static SerializationQuery? _make(
    JsonBodyReader $reader,
    DtoState state,
    Object? seed,
  ) {
    const List<Object> path = <Object>[];
    if (seed == null) $reader.giveUp();
    $reader.end();
    int issuesBefore = state.issues.length;
    if (seed is String) {
      if (!(_r0.hasMatch(seed))) {
        state.fail(
          path,
          'seed',
          IssueCodes.regex,
          DefaultMessages.regex,
          seed,
          messages: _messages,
        );
      }
    }
    if (state.issues.length != issuesBefore) return null;
    return SerializationQuery(seed: seed as String);
  }

  @override
  SerializationQuery fromMap(Map<String, dynamic> map) {
    return SerializationQuery(seed: map['seed'] as String);
  }

  @override
  Map<String, dynamic> toMap(SerializationQuery dto) {
    return <String, dynamic>{'seed': dto.seed};
  }

  @override
  void writeObject(Object object, JsonWriter writer) =>
      $writeSerializationQuery(object as SerializationQuery, writer);

  @override
  Map<String, dynamic> toJsonSchema() {
    return <String, dynamic>{
      'type': 'object',
      'title': 'SerializationQuery',
      'properties': <String, dynamic>{
        'seed': <String, dynamic>{
          'type': 'string',
          'pattern': '^(?:[a-z]{8})\$',
        },
      },
      'required': <dynamic>['seed'],
    };
  }
}

/// Writes the JSON of [SerializationQuery], as `toMap()` gives it.
void $writeSerializationQuery(SerializationQuery dto, JsonWriter writer) {
  if (writer is JsonBlockWriter) {
    int at = writer.begin();
    writer.word(at, 0x3a2264656573227b);
    writer.word(at + 8, 0x22);
    at += 9;
    at = writer.putText(at, dto.seed);
    writer.word(at, 0x7d22);
    at += 2;
    writer.end(at);
    return;
  }
  writer.run(_$SerializationQueryDto._seedKey);
  writer.string(dto.seed);
  writer.run(_$SerializationQueryDto._end);
}

/// The values of a [SerializationQuery] while its JSON is read.
final class _$SerializationQueryDraft {
  String? seed;
}

/// The checks, the converter and the JSON Schema of [ItemList].
const DtoSchema<ItemList> $ItemListDto = _$ItemListDto();

class _$ItemListDto extends DtoSchema<ItemList>
    implements JsonObjectWriter, JsonObjectReader {
  const _$ItemListDto();

  static const Map<String, String> _messages = <String, String>{};

  static final JsonKeys _jsonKeys = JsonKeys(const <String>['items']);
  static final JsonRun _itemsKey = JsonRun('{"items":[');
  static final JsonRun _end = JsonRun(']}');

  @override
  Type get type => ItemList;

  @override
  String get name => 'ItemList';

  @override
  bool get usesRequiredWhen => false;

  @override
  ItemList? convert(Object? input, DtoState state, List<Object> path) {
    if (input is! Map) {
      state.notObject(input, path, _messages);
      return null;
    }
    int issuesBefore = state.issues.length;
    // items: List<Item>
    Object? items = state.list(
      state.read(input, 'items'),
      path,
      'items',
      _messages,
    );
    if (items is List) {
      int b0 = state.issues.length;
      List<Object> q0 = <Object>[...path, 'items'];
      List<Item> o0 = <Item>[];
      for (int i0 = 0; i0 < items.length; i0++) {
        Object? x0 = state.object(items[i0], q0, i0, _messages);
        if (x0 is Map) {
          x0 = $ItemDto.convert(x0, state, <Object>[...q0, i0]) ?? invalid;
        }
        if (x0 == null || x0 is Undefined) {
          state.required(q0, i0, _messages);
        } else if (x0 is! Invalid) {
          o0.add(x0 as Item);
        }
      }
      items = state.issues.length != b0 ? invalid : o0;
    }
    if (items == null || items is Undefined || state.emptyList(items)) {
      state.required(path, 'items', _messages);
      items = invalid;
    }
    if (state.issues.length != issuesBefore && !state.allErrors) return null;
    if (items is List<Item>) {
      if (!(items.length >= 100)) {
        state.fail(
          path,
          'items',
          IssueCodes.minItems,
          DefaultMessages.minItems,
          items,
          params: const <String, Object?>{'min': 100},
          messages: _messages,
        );
      } else if (!(items.length <= 100)) {
        state.fail(
          path,
          'items',
          IssueCodes.maxItems,
          DefaultMessages.maxItems,
          items,
          params: const <String, Object?>{'max': 100},
          messages: _messages,
        );
      }
    }
    if (state.issues.length != issuesBefore) return null;
    return ItemList(items: items as List<Item>);
  }

  @override
  ItemList? readObject(JsonBodyReader $reader, DtoState state) {
    List<Item>? items;
    int $p = $reader.here;
    int $last = 0;
    inOrder:
    {
      if ($reader.wordAt($p) == 0x3a22736d65746922 &&
          $reader.wordAt($p + 1) == 0x203a22736d657469) {
        $p += 9;
      } else if ($reader.wordAt($p) == 0x3a22736d65746922) {
        $p += 8;
      } else {
        break inOrder;
      }
      if ($reader.byteAt($p) == 0x5b) {
        List<Item> $list = <Item>[];
        $p = $reader.spaceAt($p + 1);
        if ($reader.byteAt($p) != 0x5d) {
          while (true) {
            if ($reader.byteAt($p) != 0x7b) $reader.giveUp();
            $reader.enter($p + 1);
            $list.add($reader.object($ItemDto, state) as Item);
            $p = $reader.spaceAt($reader.here);
            if ($reader.byteAt($p) != 0x2c) break;
            $p = $reader.spaceAt($p + 1);
          }
          if ($reader.byteAt($p) != 0x5d) $reader.giveUp();
        }
        $p++;
        items = $list;
      } else {
        $reader.here = $p;
        items = _read0($reader, state);
        $p = $reader.here;
      }
      $last = 1;
      if ($reader.byteAt($p) != 0x7d) break inOrder;
      $reader.here = $p + 1;
      return _make($reader, state, items);
    }
    return _readRest($reader, state, $last, $p, items);
  }

  /// Reads the other keys, in any order. [$last] is the index
  /// of the key before [$p] plus 1.
  static ItemList? _readRest(
    JsonBodyReader $reader,
    DtoState state,
    int $last,
    int $p,
    List<Item>? items,
  ) {
    _$ItemListDraft $o = _$ItemListDraft()..items = items;
    JsonKeys $keys = _jsonKeys;
    $p = $last == 0 ? $reader.firstAt($p) : $reader.nextAt($p);
    loop:
    while ($p != 0) {
      switch ($keys.after($last)) {
        case 0:
          if ($reader.wordAt($p) == 0x3a22736d65746922) {
            int $at = $reader.spaceAt($p + 8);
            if ($reader.byteAt($at) == 0x5b) {
              List<Item> $list = <Item>[];
              $p = $reader.spaceAt($at + 1);
              if ($reader.byteAt($p) != 0x5d) {
                while (true) {
                  if ($reader.byteAt($p) != 0x7b) $reader.giveUp();
                  $reader.enter($p + 1);
                  $list.add($reader.object($ItemDto, state) as Item);
                  $p = $reader.spaceAt($reader.here);
                  if ($reader.byteAt($p) != 0x2c) break;
                  $p = $reader.spaceAt($p + 1);
                }
                if ($reader.byteAt($p) != 0x5d) $reader.giveUp();
              }
              $p++;
              $o.items = $list;
              $last = 1;
              $p = $reader.nextAt($p);
              if ($p == 0) break loop;
              continue loop;
            }
          }
      }
      int $key = $reader.otherKey($keys, $last, $p);
      switch ($key) {
        case 0:
          $o.items = _read0($reader, state);
        default:
          $reader.skip();
      }
      if ($key >= 0) $last = $key + 1;
      $p = $reader.nextAt($reader.here);
    }
    return _make($reader, state, $o.items);
  }

  static List<Item> _read0(JsonBodyReader $reader, DtoState state) {
    Object? items;
    if ($reader.startList()) {
      List<Item> o0 = <Item>[];
      for (bool k0 = $reader.firstItem(); k0; k0 = $reader.nextItem()) {
        Object? x0;
        x0 = $reader.startObject() ? $reader.object($ItemDto, state) : null;
        if (x0 == null || x0 is Undefined) $reader.giveUp();
        o0.add(x0 as Item);
      }
      items = o0;
    } else {
      items = null;
    }
    if (items == null || items is Undefined) $reader.giveUp();

    return items as List<Item>;
  }

  @pragma('vm:prefer-inline')
  static ItemList? _make(
    JsonBodyReader $reader,
    DtoState state,
    Object? items,
  ) {
    const List<Object> path = <Object>[];
    if (items == null || state.emptyList(items)) $reader.giveUp();
    $reader.end();
    int issuesBefore = state.issues.length;
    if (items is List<Item>) {
      if (!(items.length >= 100)) {
        state.fail(
          path,
          'items',
          IssueCodes.minItems,
          DefaultMessages.minItems,
          items,
          params: const <String, Object?>{'min': 100},
          messages: _messages,
        );
      } else if (!(items.length <= 100)) {
        state.fail(
          path,
          'items',
          IssueCodes.maxItems,
          DefaultMessages.maxItems,
          items,
          params: const <String, Object?>{'max': 100},
          messages: _messages,
        );
      }
    }
    if (state.issues.length != issuesBefore) return null;
    return ItemList(items: items as List<Item>);
  }

  @override
  ItemList fromMap(Map<String, dynamic> map) {
    return ItemList(
      items: <Item>[
        for (Object? x0 in map['items'] as List<dynamic>)
          $ItemDto.fromMap(x0 as Map<String, dynamic>),
      ],
    );
  }

  @override
  Map<String, dynamic> toMap(ItemList dto) {
    return <String, dynamic>{
      'items': <dynamic>[for (Item x0 in dto.items) $ItemDto.toMap(x0)],
    };
  }

  @override
  void writeObject(Object object, JsonWriter writer) =>
      $writeItemList(object as ItemList, writer);

  @override
  Map<String, dynamic> toJsonSchema() {
    return <String, dynamic>{
      'type': 'object',
      'title': 'ItemList',
      'properties': <String, dynamic>{
        'items': <String, dynamic>{
          'type': 'array',
          'items': <String, dynamic>{'\$ref': '#/\$defs/Item'},
          'minItems': 100,
          'maxItems': 100,
        },
      },
      'required': <dynamic>['items'],
      '\$defs': <String, dynamic>{
        'Item': <String, dynamic>{
          'type': 'object',
          'title': 'Item',
          'properties': <String, dynamic>{
            'id': <String, dynamic>{
              'type': 'integer',
              'minimum': 0,
              'maximum': 1000000,
            },
          },
          'required': <dynamic>['id'],
        },
      },
    };
  }
}

/// Writes the JSON of [ItemList], as `toMap()` gives it.
void $writeItemList(ItemList dto, JsonWriter writer) {
  if (writer is JsonBlockWriter) {
    int at = writer.begin();
    writer.word(at, 0x22736d657469227b);
    writer.word(at + 8, 0x5b3a);
    at += 10;
    {
      List<Item> items = dto.items;
      for (int i = 0; i < items.length; i++) {
        writer.room(at);
        if (i > 0) {
          writer.word(at, 0x2c);
          at += 1;
        }
        writer.end(at);
        $writeItem(items[i], writer);
        at = writer.begin();
      }
    }
    writer.room(at);
    writer.word(at, 0x7d5d);
    at += 2;
    writer.end(at);
    return;
  }
  writer.run(_$ItemListDto._itemsKey);
  {
    List<Item> items = dto.items;
    for (int i = 0; i < items.length; i++) {
      if (i > 0) writer.run(JsonRun.comma);
      $writeItem(items[i], writer);
    }
  }
  writer.run(_$ItemListDto._end);
}

/// The values of a [ItemList] while its JSON is read.
final class _$ItemListDraft {
  List<Item>? items;
}

/// The checks, the converter and the JSON Schema of [Item].
const DtoSchema<Item> $ItemDto = _$ItemDto();

class _$ItemDto extends DtoSchema<Item>
    implements JsonObjectWriter, JsonObjectReader {
  const _$ItemDto();

  static const Map<String, String> _messages = <String, String>{};

  static final JsonKeys _jsonKeys = JsonKeys(const <String>['id']);
  static final JsonRun _idKey = JsonRun('{"id":');
  static final JsonRun _end = JsonRun('}');

  @override
  Type get type => Item;

  @override
  String get name => 'Item';

  @override
  bool get usesRequiredWhen => false;

  @override
  Item? convert(Object? input, DtoState state, List<Object> path) {
    if (input is! Map) {
      state.notObject(input, path, _messages);
      return null;
    }
    int issuesBefore = state.issues.length;
    // id: int
    Object? id = state.integer(state.read(input, 'id'), path, 'id', _messages);
    if (id == null || id is Undefined) state.required(path, 'id', _messages);
    if (state.issues.length != issuesBefore && !state.allErrors) return null;
    if (id is int) {
      if (!(id >= 0)) {
        state.fail(
          path,
          'id',
          IssueCodes.min,
          DefaultMessages.min,
          id,
          params: const <String, Object?>{'min': 0},
          messages: _messages,
        );
      } else if (!(id <= 1000000)) {
        state.fail(
          path,
          'id',
          IssueCodes.max,
          DefaultMessages.max,
          id,
          params: const <String, Object?>{'max': 1000000},
          messages: _messages,
        );
      }
    }
    if (state.issues.length != issuesBefore) return null;
    return Item(id: id as int);
  }

  @override
  Item? readObject(JsonBodyReader $reader, DtoState state) {
    int? id;
    int $p = $reader.here;
    int $last = 0;
    inOrder:
    {
      if (($reader.wordAt($p) & 0xffffffffffff) == 0x203a22646922) {
        $p += 6;
      } else if (($reader.wordAt($p) & 0xffffffffff) == 0x3a22646922) {
        $p += 5;
      } else {
        break inOrder;
      }
      {
        int $value = $reader.integerAt($p);
        if ($reader.to != 0) {
          id = $value;
          $p = $reader.to;
        } else {
          $reader.here = $p;
          id = _read0($reader, state);
          $p = $reader.here;
        }
      }
      $last = 1;
      if ($reader.byteAt($p) != 0x7d) break inOrder;
      $reader.here = $p + 1;
      return _make($reader, state, id);
    }
    return _readRest($reader, state, $last, $p, id);
  }

  /// Reads the other keys, in any order. [$last] is the index
  /// of the key before [$p] plus 1.
  static Item? _readRest(
    JsonBodyReader $reader,
    DtoState state,
    int $last,
    int $p,
    int? id,
  ) {
    _$ItemDraft $o = _$ItemDraft()..id = id;
    JsonKeys $keys = _jsonKeys;
    $p = $last == 0 ? $reader.firstAt($p) : $reader.nextAt($p);
    loop:
    while ($p != 0) {
      switch ($keys.after($last)) {
        case 0:
          if (($reader.wordAt($p) & 0xffffffffff) == 0x3a22646922) {
            int $at = $reader.spaceAt($p + 5);
            {
              int $value = $reader.integerAt($at);
              if ($reader.to != 0) {
                $o.id = $value;
                $p = $reader.to;
                $last = 1;
                $p = $reader.nextAt($p);
                if ($p == 0) break loop;
                continue loop;
              }
            }
          }
      }
      int $key = $reader.otherKey($keys, $last, $p);
      switch ($key) {
        case 0:
          $o.id = _read0($reader, state);
        default:
          $reader.skip();
      }
      if ($key >= 0) $last = $key + 1;
      $p = $reader.nextAt($reader.here);
    }
    return _make($reader, state, $o.id);
  }

  static int _read0(JsonBodyReader $reader, DtoState state) {
    const List<Object> path = <Object>[];
    Object? id;
    id = state.integer($reader.integer(), path, 'id', _messages);
    if (id == null || id is Undefined) $reader.giveUp();

    return id as int;
  }

  @pragma('vm:prefer-inline')
  static Item? _make(JsonBodyReader $reader, DtoState state, Object? id) {
    const List<Object> path = <Object>[];
    if (id == null) $reader.giveUp();
    $reader.end();
    int issuesBefore = state.issues.length;
    if (id is int) {
      if (!(id >= 0)) {
        state.fail(
          path,
          'id',
          IssueCodes.min,
          DefaultMessages.min,
          id,
          params: const <String, Object?>{'min': 0},
          messages: _messages,
        );
      } else if (!(id <= 1000000)) {
        state.fail(
          path,
          'id',
          IssueCodes.max,
          DefaultMessages.max,
          id,
          params: const <String, Object?>{'max': 1000000},
          messages: _messages,
        );
      }
    }
    if (state.issues.length != issuesBefore) return null;
    return Item(id: id as int);
  }

  @override
  Item fromMap(Map<String, dynamic> map) {
    return Item(id: (map['id'] as num).toInt());
  }

  @override
  Map<String, dynamic> toMap(Item dto) {
    return <String, dynamic>{'id': dto.id};
  }

  @override
  void writeObject(Object object, JsonWriter writer) =>
      $writeItem(object as Item, writer);

  @override
  Map<String, dynamic> toJsonSchema() {
    return <String, dynamic>{
      'type': 'object',
      'title': 'Item',
      'properties': <String, dynamic>{
        'id': <String, dynamic>{
          'type': 'integer',
          'minimum': 0,
          'maximum': 1000000,
        },
      },
      'required': <dynamic>['id'],
    };
  }
}

/// Writes the JSON of [Item], as `toMap()` gives it.
void $writeItem(Item dto, JsonWriter writer) {
  if (writer is JsonBlockWriter) {
    int at = writer.begin();
    writer.word(at, 0x3a226469227b);
    at += 6;
    at = writer.putInt(at, dto.id);
    writer.word(at, 0x7d);
    at += 1;
    writer.end(at);
    return;
  }
  writer.run(_$ItemDto._idKey);
  writer.integer(dto.id);
  writer.run(_$ItemDto._end);
}

/// The values of a [Item] while its JSON is read.
final class _$ItemDraft {
  int? id;
}

/// The checks, the converter and the JSON Schema of [UserView].
const DtoSchema<UserView> $UserViewDto = _$UserViewDto();

class _$UserViewDto extends DtoSchema<UserView>
    implements JsonObjectWriter, JsonObjectReader {
  const _$UserViewDto();

  static const Map<String, String> _messages = <String, String>{};

  static final JsonKeys _jsonKeys = JsonKeys(const <String>['id']);
  static final JsonRun _idKey = JsonRun('{"id":');
  static final JsonRun _end = JsonRun('}');

  @override
  Type get type => UserView;

  @override
  String get name => 'UserView';

  @override
  bool get usesRequiredWhen => false;

  @override
  UserView? convert(Object? input, DtoState state, List<Object> path) {
    if (input is! Map) {
      state.notObject(input, path, _messages);
      return null;
    }
    int issuesBefore = state.issues.length;
    // id: String
    Object? id = state.string(state.read(input, 'id'), path, 'id', _messages);
    if (id == null || id is Undefined) state.required(path, 'id', _messages);
    if (state.issues.length != issuesBefore && !state.allErrors) return null;
    if (state.issues.length != issuesBefore) return null;
    return UserView(id: id as String);
  }

  @override
  UserView? readObject(JsonBodyReader $reader, DtoState state) {
    String? id;
    int $p = $reader.here;
    int $last = 0;
    inOrder:
    {
      if (($reader.wordAt($p) & 0xffffffffffff) == 0x203a22646922) {
        $p += 6;
      } else if (($reader.wordAt($p) & 0xffffffffff) == 0x3a22646922) {
        $p += 5;
      } else {
        break inOrder;
      }
      if ($reader.byteAt($p) == 0x22 && $reader.byteAt($p + 1) != 0x22) {
        id = $reader.textAt($p + 1);
        $p = $reader.to;
      } else {
        $reader.here = $p;
        id = _read0($reader, state);
        $p = $reader.here;
      }
      $last = 1;
      if ($reader.byteAt($p) != 0x7d) break inOrder;
      $reader.here = $p + 1;
      return _make($reader, state, id);
    }
    return _readRest($reader, state, $last, $p, id);
  }

  /// Reads the other keys, in any order. [$last] is the index
  /// of the key before [$p] plus 1.
  static UserView? _readRest(
    JsonBodyReader $reader,
    DtoState state,
    int $last,
    int $p,
    String? id,
  ) {
    _$UserViewDraft $o = _$UserViewDraft()..id = id;
    JsonKeys $keys = _jsonKeys;
    $p = $last == 0 ? $reader.firstAt($p) : $reader.nextAt($p);
    loop:
    while ($p != 0) {
      switch ($keys.after($last)) {
        case 0:
          if (($reader.wordAt($p) & 0xffffffffff) == 0x3a22646922) {
            int $at = $reader.spaceAt($p + 5);
            if ($reader.byteAt($at) == 0x22 &&
                $reader.byteAt($at + 1) != 0x22) {
              $o.id = $reader.textAt($at + 1);
              $p = $reader.to;
              $last = 1;
              $p = $reader.nextAt($p);
              if ($p == 0) break loop;
              continue loop;
            }
          }
      }
      int $key = $reader.otherKey($keys, $last, $p);
      switch ($key) {
        case 0:
          $o.id = _read0($reader, state);
        default:
          $reader.skip();
      }
      if ($key >= 0) $last = $key + 1;
      $p = $reader.nextAt($reader.here);
    }
    return _make($reader, state, $o.id);
  }

  static String _read0(JsonBodyReader $reader, DtoState state) {
    const List<Object> path = <Object>[];
    Object? id;
    id = state.string($reader.string(), path, 'id', _messages);
    if (id == null || id is Undefined) $reader.giveUp();

    return id as String;
  }

  @pragma('vm:prefer-inline')
  static UserView? _make(JsonBodyReader $reader, DtoState state, Object? id) {
    if (id == null) $reader.giveUp();
    $reader.end();
    return UserView(id: id as String);
  }

  @override
  UserView fromMap(Map<String, dynamic> map) {
    return UserView(id: map['id'] as String);
  }

  @override
  Map<String, dynamic> toMap(UserView dto) {
    return <String, dynamic>{'id': dto.id};
  }

  @override
  void writeObject(Object object, JsonWriter writer) =>
      $writeUserView(object as UserView, writer);

  @override
  Map<String, dynamic> toJsonSchema() {
    return <String, dynamic>{
      'type': 'object',
      'title': 'UserView',
      'properties': <String, dynamic>{
        'id': <String, dynamic>{'type': 'string'},
      },
      'required': <dynamic>['id'],
    };
  }
}

/// Writes the JSON of [UserView], as `toMap()` gives it.
void $writeUserView(UserView dto, JsonWriter writer) {
  if (writer is JsonBlockWriter) {
    int at = writer.begin();
    writer.word(at, 0x223a226469227b);
    at += 7;
    at = writer.putText(at, dto.id);
    writer.word(at, 0x7d22);
    at += 2;
    writer.end(at);
    return;
  }
  writer.run(_$UserViewDto._idKey);
  writer.string(dto.id);
  writer.run(_$UserViewDto._end);
}

/// The values of a [UserView] while its JSON is read.
final class _$UserViewDraft {
  String? id;
}

/// The checks, the converter and the JSON Schema of [SeedView].
const DtoSchema<SeedView> $SeedViewDto = _$SeedViewDto();

class _$SeedViewDto extends DtoSchema<SeedView>
    implements JsonObjectWriter, JsonObjectReader {
  const _$SeedViewDto();

  static const Map<String, String> _messages = <String, String>{};

  static final JsonKeys _jsonKeys = JsonKeys(const <String>['seed']);
  static final JsonRun _seedKey = JsonRun('{"seed":');
  static final JsonRun _end = JsonRun('}');

  @override
  Type get type => SeedView;

  @override
  String get name => 'SeedView';

  @override
  bool get usesRequiredWhen => false;

  @override
  SeedView? convert(Object? input, DtoState state, List<Object> path) {
    if (input is! Map) {
      state.notObject(input, path, _messages);
      return null;
    }
    int issuesBefore = state.issues.length;
    // seed: String
    Object? seed = state.string(
      state.read(input, 'seed'),
      path,
      'seed',
      _messages,
    );
    if (seed == null || seed is Undefined)
      state.required(path, 'seed', _messages);
    if (state.issues.length != issuesBefore && !state.allErrors) return null;
    if (state.issues.length != issuesBefore) return null;
    return SeedView(seed: seed as String);
  }

  @override
  SeedView? readObject(JsonBodyReader $reader, DtoState state) {
    String? seed;
    int $p = $reader.here;
    int $last = 0;
    inOrder:
    {
      if ($reader.wordAt($p) == 0x203a226465657322) {
        $p += 8;
      } else if (($reader.wordAt($p) & 0xffffffffffffff) == 0x3a226465657322) {
        $p += 7;
      } else {
        break inOrder;
      }
      if ($reader.byteAt($p) == 0x22 && $reader.byteAt($p + 1) != 0x22) {
        seed = $reader.textAt($p + 1);
        $p = $reader.to;
      } else {
        $reader.here = $p;
        seed = _read0($reader, state);
        $p = $reader.here;
      }
      $last = 1;
      if ($reader.byteAt($p) != 0x7d) break inOrder;
      $reader.here = $p + 1;
      return _make($reader, state, seed);
    }
    return _readRest($reader, state, $last, $p, seed);
  }

  /// Reads the other keys, in any order. [$last] is the index
  /// of the key before [$p] plus 1.
  static SeedView? _readRest(
    JsonBodyReader $reader,
    DtoState state,
    int $last,
    int $p,
    String? seed,
  ) {
    _$SeedViewDraft $o = _$SeedViewDraft()..seed = seed;
    JsonKeys $keys = _jsonKeys;
    $p = $last == 0 ? $reader.firstAt($p) : $reader.nextAt($p);
    loop:
    while ($p != 0) {
      switch ($keys.after($last)) {
        case 0:
          if (($reader.wordAt($p) & 0xffffffffffffff) == 0x3a226465657322) {
            int $at = $reader.spaceAt($p + 7);
            if ($reader.byteAt($at) == 0x22 &&
                $reader.byteAt($at + 1) != 0x22) {
              $o.seed = $reader.textAt($at + 1);
              $p = $reader.to;
              $last = 1;
              $p = $reader.nextAt($p);
              if ($p == 0) break loop;
              continue loop;
            }
          }
      }
      int $key = $reader.otherKey($keys, $last, $p);
      switch ($key) {
        case 0:
          $o.seed = _read0($reader, state);
        default:
          $reader.skip();
      }
      if ($key >= 0) $last = $key + 1;
      $p = $reader.nextAt($reader.here);
    }
    return _make($reader, state, $o.seed);
  }

  static String _read0(JsonBodyReader $reader, DtoState state) {
    const List<Object> path = <Object>[];
    Object? seed;
    seed = state.string($reader.string(), path, 'seed', _messages);
    if (seed == null || seed is Undefined) $reader.giveUp();

    return seed as String;
  }

  @pragma('vm:prefer-inline')
  static SeedView? _make(JsonBodyReader $reader, DtoState state, Object? seed) {
    if (seed == null) $reader.giveUp();
    $reader.end();
    return SeedView(seed: seed as String);
  }

  @override
  SeedView fromMap(Map<String, dynamic> map) {
    return SeedView(seed: map['seed'] as String);
  }

  @override
  Map<String, dynamic> toMap(SeedView dto) {
    return <String, dynamic>{'seed': dto.seed};
  }

  @override
  void writeObject(Object object, JsonWriter writer) =>
      $writeSeedView(object as SeedView, writer);

  @override
  Map<String, dynamic> toJsonSchema() {
    return <String, dynamic>{
      'type': 'object',
      'title': 'SeedView',
      'properties': <String, dynamic>{
        'seed': <String, dynamic>{'type': 'string'},
      },
      'required': <dynamic>['seed'],
    };
  }
}

/// Writes the JSON of [SeedView], as `toMap()` gives it.
void $writeSeedView(SeedView dto, JsonWriter writer) {
  if (writer is JsonBlockWriter) {
    int at = writer.begin();
    writer.word(at, 0x3a2264656573227b);
    writer.word(at + 8, 0x22);
    at += 9;
    at = writer.putText(at, dto.seed);
    writer.word(at, 0x7d22);
    at += 2;
    writer.end(at);
    return;
  }
  writer.run(_$SeedViewDto._seedKey);
  writer.string(dto.seed);
  writer.run(_$SeedViewDto._end);
}

/// The values of a [SeedView] while its JSON is read.
final class _$SeedViewDraft {
  String? seed;
}

/// The checks, the converter and the JSON Schema of [ChecksumView].
const DtoSchema<ChecksumView> $ChecksumViewDto = _$ChecksumViewDto();

class _$ChecksumViewDto extends DtoSchema<ChecksumView>
    implements JsonObjectWriter, JsonObjectReader {
  const _$ChecksumViewDto();

  static const Map<String, String> _messages = <String, String>{};

  static final JsonKeys _jsonKeys = JsonKeys(const <String>[
    'count',
    'checksum',
  ]);
  static final JsonRun _countKey = JsonRun('{"count":');
  static final JsonRun _checksumKey = JsonRun(',"checksum":');
  static final JsonRun _end = JsonRun('}');

  @override
  Type get type => ChecksumView;

  @override
  String get name => 'ChecksumView';

  @override
  bool get usesRequiredWhen => false;

  @override
  ChecksumView? convert(Object? input, DtoState state, List<Object> path) {
    if (input is! Map) {
      state.notObject(input, path, _messages);
      return null;
    }
    int issuesBefore = state.issues.length;
    // count: int
    Object? count = state.integer(
      state.read(input, 'count'),
      path,
      'count',
      _messages,
    );
    if (count == null || count is Undefined)
      state.required(path, 'count', _messages);
    // checksum: int
    Object? checksum = state.integer(
      state.read(input, 'checksum'),
      path,
      'checksum',
      _messages,
    );
    if (checksum == null || checksum is Undefined)
      state.required(path, 'checksum', _messages);
    if (state.issues.length != issuesBefore && !state.allErrors) return null;
    if (state.issues.length != issuesBefore) return null;
    return ChecksumView(count: count as int, checksum: checksum as int);
  }

  @override
  ChecksumView? readObject(JsonBodyReader $reader, DtoState state) {
    int? count;
    int? checksum;
    int $p = $reader.here;
    int $last = 0;
    inOrder:
    {
      if ($reader.wordAt($p) == 0x3a22746e756f6322 &&
          $reader.wordAt($p + 1) == 0x203a22746e756f63) {
        $p += 9;
      } else if ($reader.wordAt($p) == 0x3a22746e756f6322) {
        $p += 8;
      } else {
        break inOrder;
      }
      {
        int $value = $reader.integerAt($p);
        if ($reader.to != 0) {
          count = $value;
          $p = $reader.to;
        } else {
          $reader.here = $p;
          count = _read0($reader, state);
          $p = $reader.here;
        }
      }
      $last = 1;
      if ($reader.wordAt($p) == 0x736b63656863222c &&
          $reader.wordAt($p + 4) == 0x3a226d75736b6365) {
        $p += 12;
      } else if ($reader.wordAt($p) == 0x6b6365686322202c &&
          $reader.wordAt($p + 6) == 0x203a226d75736b63) {
        $p += 14;
      } else {
        break inOrder;
      }
      {
        int $value = $reader.integerAt($p);
        if ($reader.to != 0) {
          checksum = $value;
          $p = $reader.to;
        } else {
          $reader.here = $p;
          checksum = _read1($reader, state);
          $p = $reader.here;
        }
      }
      $last = 2;
      if ($reader.byteAt($p) != 0x7d) break inOrder;
      $reader.here = $p + 1;
      return _make($reader, state, count, checksum);
    }
    return _readRest($reader, state, $last, $p, count, checksum);
  }

  /// Reads the other keys, in any order. [$last] is the index
  /// of the key before [$p] plus 1.
  static ChecksumView? _readRest(
    JsonBodyReader $reader,
    DtoState state,
    int $last,
    int $p,
    int? count,
    int? checksum,
  ) {
    _$ChecksumViewDraft $o = _$ChecksumViewDraft()
      ..count = count
      ..checksum = checksum;
    JsonKeys $keys = _jsonKeys;
    $p = $last == 0 ? $reader.firstAt($p) : $reader.nextAt($p);
    loop:
    while ($p != 0) {
      switch ($keys.after($last)) {
        case 0:
          if ($reader.wordAt($p) == 0x3a22746e756f6322) {
            int $at = $reader.spaceAt($p + 8);
            {
              int $value = $reader.integerAt($at);
              if ($reader.to != 0) {
                $o.count = $value;
                $p = $reader.to;
                $last = 1;
                $p = $reader.nextAt($p);
                if ($p == 0) break loop;
                continue loop;
              }
            }
          }
        case 1:
          if ($reader.wordAt($p) == 0x75736b6365686322 &&
              $reader.wordAt($p + 3) == 0x3a226d75736b6365) {
            int $at = $reader.spaceAt($p + 11);
            {
              int $value = $reader.integerAt($at);
              if ($reader.to != 0) {
                $o.checksum = $value;
                $p = $reader.to;
                $last = 2;
                $p = $reader.nextAt($p);
                if ($p == 0) break loop;
                continue loop;
              }
            }
          }
      }
      int $key = $reader.otherKey($keys, $last, $p);
      switch ($key) {
        case 0:
          $o.count = _read0($reader, state);
        case 1:
          $o.checksum = _read1($reader, state);
        default:
          $reader.skip();
      }
      if ($key >= 0) $last = $key + 1;
      $p = $reader.nextAt($reader.here);
    }
    return _make($reader, state, $o.count, $o.checksum);
  }

  static int _read0(JsonBodyReader $reader, DtoState state) {
    const List<Object> path = <Object>[];
    Object? count;
    count = state.integer($reader.integer(), path, 'count', _messages);
    if (count == null || count is Undefined) $reader.giveUp();

    return count as int;
  }

  static int _read1(JsonBodyReader $reader, DtoState state) {
    const List<Object> path = <Object>[];
    Object? checksum;
    checksum = state.integer($reader.integer(), path, 'checksum', _messages);
    if (checksum == null || checksum is Undefined) $reader.giveUp();

    return checksum as int;
  }

  @pragma('vm:prefer-inline')
  static ChecksumView? _make(
    JsonBodyReader $reader,
    DtoState state,
    Object? count,
    Object? checksum,
  ) {
    if (count == null) $reader.giveUp();
    if (checksum == null) $reader.giveUp();
    $reader.end();
    return ChecksumView(count: count as int, checksum: checksum as int);
  }

  @override
  ChecksumView fromMap(Map<String, dynamic> map) {
    return ChecksumView(
      count: (map['count'] as num).toInt(),
      checksum: (map['checksum'] as num).toInt(),
    );
  }

  @override
  Map<String, dynamic> toMap(ChecksumView dto) {
    return <String, dynamic>{'count': dto.count, 'checksum': dto.checksum};
  }

  @override
  void writeObject(Object object, JsonWriter writer) =>
      $writeChecksumView(object as ChecksumView, writer);

  @override
  Map<String, dynamic> toJsonSchema() {
    return <String, dynamic>{
      'type': 'object',
      'title': 'ChecksumView',
      'properties': <String, dynamic>{
        'count': <String, dynamic>{'type': 'integer'},
        'checksum': <String, dynamic>{'type': 'integer'},
      },
      'required': <dynamic>['count', 'checksum'],
    };
  }
}

/// Writes the JSON of [ChecksumView], as `toMap()` gives it.
void $writeChecksumView(ChecksumView dto, JsonWriter writer) {
  if (writer is JsonBlockWriter) {
    int at = writer.begin();
    writer.word(at, 0x22746e756f63227b);
    writer.word(at + 8, 0x3a);
    at += 9;
    at = writer.putInt(at, dto.count);
    writer.word(at, 0x736b63656863222c);
    writer.word(at + 8, 0x3a226d75);
    at += 12;
    at = writer.putInt(at, dto.checksum);
    writer.word(at, 0x7d);
    at += 1;
    writer.end(at);
    return;
  }
  writer.run(_$ChecksumViewDto._countKey);
  writer.integer(dto.count);
  writer.run(_$ChecksumViewDto._checksumKey);
  writer.integer(dto.checksum);
  writer.run(_$ChecksumViewDto._end);
}

/// The values of a [ChecksumView] while its JSON is read.
final class _$ChecksumViewDraft {
  int? count;
  int? checksum;
}

/// The checks, the converter and the JSON Schema of [UploadView].
const DtoSchema<UploadView> $UploadViewDto = _$UploadViewDto();

class _$UploadViewDto extends DtoSchema<UploadView>
    implements JsonObjectWriter, JsonObjectReader {
  const _$UploadViewDto();

  static const Map<String, String> _messages = <String, String>{};

  static final JsonKeys _jsonKeys = JsonKeys(const <String>[
    'first_byte',
    'last_byte',
    'checksum',
  ]);
  static final JsonRun _firstByteKey = JsonRun('{"first_byte":');
  static final JsonRun _lastByteKey = JsonRun(',"last_byte":');
  static final JsonRun _checksumKey = JsonRun(',"checksum":');
  static final JsonRun _end = JsonRun('}');

  @override
  Type get type => UploadView;

  @override
  String get name => 'UploadView';

  @override
  bool get usesRequiredWhen => false;

  @override
  UploadView? convert(Object? input, DtoState state, List<Object> path) {
    if (input is! Map) {
      state.notObject(input, path, _messages);
      return null;
    }
    int issuesBefore = state.issues.length;
    // firstByte: int?
    Object? firstByte = state.integer(
      state.read(input, 'first_byte'),
      path,
      'first_byte',
      _messages,
    );
    // lastByte: int?
    Object? lastByte = state.integer(
      state.read(input, 'last_byte'),
      path,
      'last_byte',
      _messages,
    );
    // checksum: String
    Object? checksum = state.string(
      state.read(input, 'checksum'),
      path,
      'checksum',
      _messages,
    );
    if (checksum == null || checksum is Undefined)
      state.required(path, 'checksum', _messages);
    if (state.issues.length != issuesBefore && !state.allErrors) return null;
    if (state.issues.length != issuesBefore) return null;
    return UploadView(
      firstByte: firstByte is Undefined ? null : firstByte as int?,
      lastByte: lastByte is Undefined ? null : lastByte as int?,
      checksum: checksum as String,
    );
  }

  @override
  UploadView? readObject(JsonBodyReader $reader, DtoState state) {
    Object? firstByte = undefined;
    Object? lastByte = undefined;
    String? checksum;
    int $p = $reader.here;
    int $last = 0;
    inOrder:
    {
      if ($reader.byteAt($p) == 0x2c) $reader.giveUp();
      {
        int $key = $p;
        if ($reader.wordAt($p) == 0x625f747372696622 &&
            $reader.wordAt($p + 6) == 0x203a22657479625f) {
          $p += 14;
        } else if ($reader.wordAt($p) == 0x625f747372696622 &&
            $reader.wordAt($p + 5) == 0x3a22657479625f74) {
          $p += 13;
        }
        if ($p != $key) {
          {
            int $value = $reader.integerAt($p);
            if ($reader.to != 0) {
              firstByte = $value;
              $p = $reader.to;
            } else {
              $reader.here = $p;
              firstByte = _read0($reader, state);
              $p = $reader.here;
            }
          }
          $last = 1;
        }
      }
      {
        int $key = $p;
        if ($reader.wordAt($p) == 0x625f7473616c222c &&
            $reader.wordAt($p + 5) == 0x3a22657479625f74) {
          $p += 13;
        } else if ($reader.wordAt($p) == 0x5f7473616c22202c &&
            $reader.wordAt($p + 7) == 0x203a22657479625f) {
          $p += 15;
        }
        if ($p != $key) {
          {
            int $value = $reader.integerAt($p);
            if ($reader.to != 0) {
              lastByte = $value;
              $p = $reader.to;
            } else {
              $reader.here = $p;
              lastByte = _read1($reader, state);
              $p = $reader.here;
            }
          }
          $last = 2;
        }
      }
      if ($reader.wordAt($p) == 0x736b63656863222c &&
          $reader.wordAt($p + 4) == 0x3a226d75736b6365) {
        $p += 12;
      } else if ($reader.wordAt($p) == 0x6b6365686322202c &&
          $reader.wordAt($p + 6) == 0x203a226d75736b63) {
        $p += 14;
      } else {
        break inOrder;
      }
      if ($reader.byteAt($p) == 0x22 && $reader.byteAt($p + 1) != 0x22) {
        checksum = $reader.textAt($p + 1);
        $p = $reader.to;
      } else {
        $reader.here = $p;
        checksum = _read2($reader, state);
        $p = $reader.here;
      }
      $last = 3;
      if ($reader.byteAt($p) != 0x7d) break inOrder;
      $reader.here = $p + 1;
      return _make($reader, state, firstByte, lastByte, checksum);
    }
    return _readRest($reader, state, $last, $p, firstByte, lastByte, checksum);
  }

  /// Reads the other keys, in any order. [$last] is the index
  /// of the key before [$p] plus 1.
  static UploadView? _readRest(
    JsonBodyReader $reader,
    DtoState state,
    int $last,
    int $p,
    Object? firstByte,
    Object? lastByte,
    String? checksum,
  ) {
    _$UploadViewDraft $o = _$UploadViewDraft()
      ..firstByte = firstByte
      ..lastByte = lastByte
      ..checksum = checksum;
    JsonKeys $keys = _jsonKeys;
    $p = $last == 0 ? $reader.firstAt($p) : $reader.nextAt($p);
    loop:
    while ($p != 0) {
      switch ($keys.after($last)) {
        case 0:
          if ($reader.wordAt($p) == 0x625f747372696622 &&
              $reader.wordAt($p + 5) == 0x3a22657479625f74) {
            int $at = $reader.spaceAt($p + 13);
            {
              int $value = $reader.integerAt($at);
              if ($reader.to != 0) {
                $o.firstByte = $value;
                $p = $reader.to;
                $last = 1;
                $p = $reader.nextAt($p);
                if ($p == 0) break loop;
                continue loop;
              } else {
                $reader.here = $at;
                $o.firstByte = _read0($reader, state);
                $p = $reader.here;
                $last = 1;
                $p = $reader.nextAt($p);
                if ($p == 0) break loop;
                continue loop;
              }
            }
          }
        case 1:
          if ($reader.wordAt($p) == 0x79625f7473616c22 &&
              $reader.wordAt($p + 4) == 0x3a22657479625f74) {
            int $at = $reader.spaceAt($p + 12);
            {
              int $value = $reader.integerAt($at);
              if ($reader.to != 0) {
                $o.lastByte = $value;
                $p = $reader.to;
                $last = 2;
                $p = $reader.nextAt($p);
                if ($p == 0) break loop;
                continue loop;
              } else {
                $reader.here = $at;
                $o.lastByte = _read1($reader, state);
                $p = $reader.here;
                $last = 2;
                $p = $reader.nextAt($p);
                if ($p == 0) break loop;
                continue loop;
              }
            }
          }
        case 2:
          if ($reader.wordAt($p) == 0x75736b6365686322 &&
              $reader.wordAt($p + 3) == 0x3a226d75736b6365) {
            int $at = $reader.spaceAt($p + 11);
            if ($reader.byteAt($at) == 0x22 &&
                $reader.byteAt($at + 1) != 0x22) {
              $o.checksum = $reader.textAt($at + 1);
              $p = $reader.to;
              $last = 3;
              $p = $reader.nextAt($p);
              if ($p == 0) break loop;
              continue loop;
            }
          }
      }
      int $key = $reader.otherKey($keys, $last, $p);
      switch ($key) {
        case 0:
          $o.firstByte = _read0($reader, state);
        case 1:
          $o.lastByte = _read1($reader, state);
        case 2:
          $o.checksum = _read2($reader, state);
        default:
          $reader.skip();
      }
      if ($key >= 0) $last = $key + 1;
      $p = $reader.nextAt($reader.here);
    }
    return _make($reader, state, $o.firstByte, $o.lastByte, $o.checksum);
  }

  static Object? _read0(JsonBodyReader $reader, DtoState state) {
    const List<Object> path = <Object>[];
    Object? firstByte;
    firstByte = state.integer($reader.integer(), path, 'first_byte', _messages);

    return firstByte;
  }

  static Object? _read1(JsonBodyReader $reader, DtoState state) {
    const List<Object> path = <Object>[];
    Object? lastByte;
    lastByte = state.integer($reader.integer(), path, 'last_byte', _messages);

    return lastByte;
  }

  static String _read2(JsonBodyReader $reader, DtoState state) {
    const List<Object> path = <Object>[];
    Object? checksum;
    checksum = state.string($reader.string(), path, 'checksum', _messages);
    if (checksum == null || checksum is Undefined) $reader.giveUp();

    return checksum as String;
  }

  @pragma('vm:prefer-inline')
  static UploadView? _make(
    JsonBodyReader $reader,
    DtoState state,
    Object? firstByte,
    Object? lastByte,
    Object? checksum,
  ) {
    if (checksum == null) $reader.giveUp();
    $reader.end();
    return UploadView(
      firstByte: firstByte is Undefined ? null : firstByte as int?,
      lastByte: lastByte is Undefined ? null : lastByte as int?,
      checksum: checksum as String,
    );
  }

  @override
  UploadView fromMap(Map<String, dynamic> map) {
    return UploadView(
      firstByte: map['first_byte'] == null
          ? null
          : ((map['first_byte'] as num).toInt()),
      lastByte: map['last_byte'] == null
          ? null
          : ((map['last_byte'] as num).toInt()),
      checksum: map['checksum'] as String,
    );
  }

  @override
  Map<String, dynamic> toMap(UploadView dto) {
    return <String, dynamic>{
      'first_byte': dto.firstByte,
      'last_byte': dto.lastByte,
      'checksum': dto.checksum,
    };
  }

  @override
  void writeObject(Object object, JsonWriter writer) =>
      $writeUploadView(object as UploadView, writer);

  @override
  Map<String, dynamic> toJsonSchema() {
    return <String, dynamic>{
      'type': 'object',
      'title': 'UploadView',
      'properties': <String, dynamic>{
        'first_byte': <String, dynamic>{
          'type': <dynamic>['integer', 'null'],
        },
        'last_byte': <String, dynamic>{
          'type': <dynamic>['integer', 'null'],
        },
        'checksum': <String, dynamic>{'type': 'string'},
      },
      'required': <dynamic>['checksum'],
    };
  }
}

/// Writes the JSON of [UploadView], as `toMap()` gives it.
void $writeUploadView(UploadView dto, JsonWriter writer) {
  if (writer is JsonBlockWriter) {
    int at = writer.begin();
    writer.word(at, 0x5f7473726966227b);
    writer.word(at + 8, 0x3a2265747962);
    at += 14;
    writer.end(at);
    writer.integer(dto.firstByte);
    at = writer.begin();
    writer.word(at, 0x625f7473616c222c);
    writer.word(at + 8, 0x3a22657479);
    at += 13;
    writer.end(at);
    writer.integer(dto.lastByte);
    at = writer.begin();
    writer.word(at, 0x736b63656863222c);
    writer.word(at + 8, 0x223a226d75);
    at += 13;
    at = writer.putText(at, dto.checksum);
    writer.word(at, 0x7d22);
    at += 2;
    writer.end(at);
    return;
  }
  writer.run(_$UploadViewDto._firstByteKey);
  writer.integer(dto.firstByte);
  writer.run(_$UploadViewDto._lastByteKey);
  writer.integer(dto.lastByte);
  writer.run(_$UploadViewDto._checksumKey);
  writer.string(dto.checksum);
  writer.run(_$UploadViewDto._end);
}

/// The values of a [UploadView] while its JSON is read.
final class _$UploadViewDraft {
  Object? firstByte = undefined;
  Object? lastByte = undefined;
  String? checksum;
}
