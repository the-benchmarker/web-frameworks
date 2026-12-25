# web_frameworks/core

Pure/alloc Z3-verified validation, JSON serialization/deserialization, media-type negotiation,
and RFC 7578 multipart upload parsing + SHA-256 hashing for the `the-benchmarker/web-frameworks`
v2 contract. Zero network, filesystem, or I/O capabilities.

## Permissions
- Only: `alloc`

## Dependencies
- `std/core` (allow: `pure`)
- `std/alloc` (allow: `alloc`)
- `std/json` (allow: `alloc`)

## Limits
- Wasm size: <= 48 KB
- Max fn params: <= 10
- Max fn branches: <= 55
- Max loop depth: <= 4
- Max fn lines: <= 140
- Max file lines: <= 480
- Overflow: checked

## Behavior

### `percent_decode_strict(src: bytes, start: int, length: int) -> bytes`
Percent-decodes `src[start..start+length)` strictly, returning empty bytes on invalid `%XX`
escapes and otherwise prefixing a `0x00` status byte ahead of the decoded payload (`len >= 1`).

- Given `0 <= start and 0 <= length and start + length <= len(src)`
- Returns `len(result) == 0 or len(result) <= length + 1`

| src | start | length | returns |
| --- | --- | --- | --- |
| "00000042" | 0 | 8 | "\u000000000042" |
| "%30%30%30%30%30%30%34%32" | 0 | 24 | "\u000000000042" |
| "%ZZ" | 0 | 3 | "" |

### `validate_user_id(raw_id: bytes) -> bytes`
Percent-decodes `raw_id` and verifies it is an exact 8-character ASCII digit string (`0`..`9`,
preserving leading zeros). Returns the 8-byte decoded ID or empty bytes on invalid input.

- Returns `len(result) == 0 or len(result) == 8`

| raw_id | returns |
| --- | --- |
| "00000042" | "00000042" |
| "00000000" | "00000000" |
| "%30%30%30%30%30%30%34%32" | "00000042" |
| "42" | "" |
| "0000004a" | "" |

### `validate_serialization_query(raw_query: bytes) -> bytes`
Validates a raw query string for `GET /serialization`: requires exactly one parameter whose
percent-decoded name is `"seed"` and whose percent-decoded value is 8 lowercase ASCII letters
(`a`..`z`), rejecting duplicates (including percent-encoded names like `%73eed`) and extra params.

- Returns `len(result) == 0 or len(result) == 8`

| raw_query | returns |
| --- | --- |
| "seed=abcdefgh" | "abcdefgh" |
| "%73eed=abcdefgh" | "abcdefgh" |
| "seed=abcdefgh&%73eed=zzzzzzzz" | "" |
| "seed=ABCDEFGH" | "" |
| "seed=abc" | "" |
| "" | "" |

### `build_user_json(id: bytes) -> bytes`
Serializes `{"id":"<id>"}` fresh using `std/json/builder`.

- Returns `len(result) >= 9`

| id | returns |
| --- | --- |
| "00000042" | "{\"id\":\"00000042\"}" |

### `build_serialization_json(seed: bytes) -> bytes`
Dynamically builds and serializes a JSON array of exactly 100 `{"seed":"<seed>"}` objects.

- Returns `len(result) >= 1000`

### `is_json_content_type(ct: bytes) -> bool`
Returns `true` iff `ct` specifies a standard JSON media type (`application/json`, `*/*+json`,
`text/x-json`, or `application/jsonrequest`, case-insensitive, optional `; parameters`).

| ct | returns |
| --- | --- |
| "application/json" | true |
| "application/json; charset=utf-8" | true |
| "application/problem+json" | true |
| "text/x-json" | true |
| "application/jsonrequest" | true |
| "text/plain" | false |
| "" | false |

### `parse_integral_id_span(src: bytes, start: int, end: int) -> int`
Parses a JSON numeric integral `id` in `0..=1000000` (accepting `2` and `2.0`, rejecting strings,
booleans, null, negatives, fractional values like `2.5`, and values `> 1000000`). Returns `-1`
on invalid input.

- Given `0 <= start and start <= end and end <= len(src)`
- Returns `-1 <= result <= 1000000`

| src | start | end | returns |
| --- | --- | --- | --- |
| "42" | 0 | 2 | 42 |
| "2.0" | 0 | 3 | 2 |
| "0" | 0 | 1 | 0 |
| "1000000" | 0 | 7 | 1000000 |
| "1000001" | 0 | 7 | -1 |
| "2.5" | 0 | 3 | -1 |
| "\"2\"" | 0 | 3 | -1 |
| "true" | 0 | 4 | -1 |

### `eval_deserialization_body(body: bytes) -> bytes`
Validates and parses `POST /deserialization` JSON body (`{"items":[...100 objects with integral id 0..=1000000...]}`)
and returns `{"count":100,"checksum":<sum>}`, or empty bytes on invalid input.

- Returns `len(result) == 0 or len(result) >= 24`

| body | returns |
| --- | --- |
| "{\"items\":[]}" | "" |
| "{\"items\":[{\"id\":0},{\"id\":1},{\"id\":2},{\"id\":3},{\"id\":4},{\"id\":5},{\"id\":6},{\"id\":7},{\"id\":8},{\"id\":9},{\"id\":10},{\"id\":11},{\"id\":12},{\"id\":13},{\"id\":14},{\"id\":15},{\"id\":16},{\"id\":17},{\"id\":18},{\"id\":19},{\"id\":20},{\"id\":21},{\"id\":22},{\"id\":23},{\"id\":24},{\"id\":25},{\"id\":26},{\"id\":27},{\"id\":28},{\"id\":29},{\"id\":30},{\"id\":31},{\"id\":32},{\"id\":33},{\"id\":34},{\"id\":35},{\"id\":36},{\"id\":37},{\"id\":38},{\"id\":39},{\"id\":40},{\"id\":41},{\"id\":42},{\"id\":43},{\"id\":44},{\"id\":45},{\"id\":46},{\"id\":47},{\"id\":48},{\"id\":49},{\"id\":50},{\"id\":51},{\"id\":52},{\"id\":53},{\"id\":54},{\"id\":55},{\"id\":56},{\"id\":57},{\"id\":58},{\"id\":59},{\"id\":60},{\"id\":61},{\"id\":62},{\"id\":63},{\"id\":64},{\"id\":65},{\"id\":66},{\"id\":67},{\"id\":68},{\"id\":69},{\"id\":70},{\"id\":71},{\"id\":72},{\"id\":73},{\"id\":74},{\"id\":75},{\"id\":76},{\"id\":77},{\"id\":78},{\"id\":79},{\"id\":80},{\"id\":81},{\"id\":82},{\"id\":83},{\"id\":84},{\"id\":85},{\"id\":86},{\"id\":87},{\"id\":88},{\"id\":89},{\"id\":90},{\"id\":91},{\"id\":92},{\"id\":93},{\"id\":94},{\"id\":95},{\"id\":96},{\"id\":97},{\"id\":98},{\"id\":99}]}" | "{\"count\":100,\"checksum\":4950}" |

### `eval_deserialization_slice(raw: bytes, start: int, length: int) -> bytes`
Zero-copy variant of `eval_deserialization_body` validating and summing `raw[start..start + length)`
in place without copying the JSON request body.

- Given `0 <= start and 0 <= length and start <= len(raw) and length <= len(raw) - start`
- Returns `len(result) == 0 or len(result) >= 24`

| raw | start | length | returns |
| --- | --- | --- | --- |
| "HDR\r\n\r\n{\"items\":[]}" | 7 | 12 | "" |

### `extract_multipart_boundary(ct: bytes) -> bytes`
Validates `Content-Type` for `POST /upload`. Returns `"\x01"` when the media type is not
`multipart/form-data` (`415`), empty bytes when `multipart/form-data` has a missing or invalid
boundary (`400`), or `"\x00" + boundary` on success.

- Returns `len(result) <= 72`

| ct | returns |
| --- | --- |
| "multipart/form-data; boundary=----WebKit7MA4YWxkTrZu0gW" | "\u0000----WebKit7MA4YWxkTrZu0gW" |
| "multipart/form-data; boundary=\"abc123\"" | "\u0000abc123" |
| "multipart/form-data" | "" |
| "application/json" | "\u0001" |
| "" | "\u0001" |

### `eval_multipart_upload(body: bytes, boundary: bytes) -> bytes`
Parses an RFC 7578 multipart body with `boundary`, requiring exactly one uploaded file part named
`"file"` with a non-empty `filename` (ignoring `filename=""` unselected inputs and other form
fields), and returns `{"first_byte":<u8|null>,"last_byte":<u8|null>,"checksum":"<sha256-hex>"}`,
or empty bytes on malformed/missing/repeated file input.

- Returns `len(result) == 0 or len(result) >= 90`

| body | boundary | returns |
| --- | --- | --- |
| "--B\r\nContent-Disposition: form-data; name=\"file\"; filename=\"a.bin\"\r\n\r\nabcd\r\n--B--\r\n" | "B" | "{\"first_byte\":97,\"last_byte\":100,\"checksum\":\"88d4266fd4e6338d13b845fcf289579d209c897823b9217da3e161936f031589\"}" |
| "--B\r\nContent-Disposition: form-data; name=\"file\"; filename=\"empty.bin\"\r\n\r\n\r\n--B--\r\n" | "B" | "{\"first_byte\":null,\"last_byte\":null,\"checksum\":\"e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855\"}" |
| "--B\r\nContent-Disposition: form-data; name=\"file\"; filename=\"\"\r\n\r\nabc\r\n--B--\r\n" | "B" | "" |

### `eval_multipart_upload_slice(raw: bytes, start: int, length: int, boundary: bytes) -> bytes`
Zero-copy variant of `eval_multipart_upload` parsing and SHA-256 hashing `raw[start..start + length)`
in place without copying the uploaded file bytes.

- Given `0 <= start and 0 <= length and start <= len(raw) and length <= len(raw) - start`
- Returns `len(result) == 0 or len(result) >= 90`

| raw | start | length | boundary | returns |
| --- | --- | --- | --- | --- |
| "HDR\r\n\r\n--B\r\nContent-Disposition: form-data; name=\"file\"; filename=\"a.bin\"\r\n\r\nabcd\r\n--B--\r\n" | 7 | 85 | "B" | "{\"first_byte\":97,\"last_byte\":100,\"checksum\":\"88d4266fd4e6338d13b845fcf289579d209c897823b9217da3e161936f031589\"}" |
