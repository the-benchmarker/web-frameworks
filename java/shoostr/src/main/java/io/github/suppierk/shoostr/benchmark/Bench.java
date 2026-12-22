package io.github.suppierk.shoostr.benchmark;

import static com.fasterxml.jackson.databind.DeserializationFeature.FAIL_ON_TRAILING_TOKENS;
import static com.fasterxml.jackson.databind.DeserializationFeature.USE_BIG_DECIMAL_FOR_FLOATS;

import com.fasterxml.jackson.core.JsonParser;
import com.fasterxml.jackson.core.JsonProcessingException;
import com.fasterxml.jackson.core.JsonToken;
import com.fasterxml.jackson.databind.DeserializationContext;
import com.fasterxml.jackson.databind.JsonDeserializer;
import com.fasterxml.jackson.databind.annotation.JsonDeserialize;
import com.fasterxml.jackson.databind.json.JsonMapper;
import io.github.suppierk.shoostr.Codec;
import io.github.suppierk.shoostr.Options;
import io.github.suppierk.shoostr.Request;
import io.github.suppierk.shoostr.Shoostr;
import io.github.suppierk.shoostr.http.HttpHeaders;
import io.github.suppierk.shoostr.http.MediaType;
import io.github.suppierk.shoostr.http.exceptions.BadRequestException;
import io.github.suppierk.shoostr.http.exceptions.UnsupportedMediaTypeException;
import java.io.IOException;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;

public final class Bench {
  private static final int ITEM_COUNT = 100;
  private static final int UPLOAD_BUFFER_SIZE = 16 * 1024;
  private static final int MAX_ID = 1_000_000;
  private static final Pattern PATH_ID = Pattern.compile("\\d{8}");
  private static final Pattern SEED = Pattern.compile("[a-z]{8}");

  private Bench() {}

  public static void main(String[] args) throws Exception {
    var options = new Options();
    options.setPort(Integer.parseInt(System.getenv().getOrDefault("PORT", "3000")));

    new Shoostr(options)
        .codec(new JsonCodec())
        .routes(
            routes -> {
              routes.get("/", (request, response) -> response.status(200));

              routes.get(
                  "/user/{id}",
                  (request, response) -> {
                    var id = request.pathParam("id").orElseThrow();
                    if (!PATH_ID.matcher(id).matches()) {
                      throw new BadRequestException();
                    }

                    response.body(MediaType.APPLICATION_JSON, Map.of("id", id));
                  });

              routes.post("/user", (request, response) -> response.status(200));

              routes.get(
                  "/serialization",
                  (request, response) ->
                      response.body(MediaType.APPLICATION_JSON, repeatSeed(request)));

              routes.post(
                  "/deserialization",
                  (request, response) ->
                      response.body(MediaType.APPLICATION_JSON, sumItemIds(request)));

              routes.post(
                  "/upload",
                  (request, response) ->
                      response.body(MediaType.APPLICATION_JSON, uploadSummary(request)));
            })
        .start();
  }

  private static List<Map<String, String>> repeatSeed(Request request) {
    final var query = request.queryParamMap();
    final var seeds = query.getOrDefault("seed", List.of());
    if (query.size() != 1 || seeds.size() != 1 || !SEED.matcher(seeds.getFirst()).matches()) {
      throw new BadRequestException();
    }

    final var seed = seeds.getFirst();
    final var items = new ArrayList<Map<String, String>>(ITEM_COUNT);
    for (var index = 0; index < ITEM_COUNT; index++) {
      items.add(Map.of("seed", seed));
    }

    return items;
  }

  private static Summary sumItemIds(Request.Typed request) throws Exception {
    if (!isJson(mediaType(request))) {
      throw new UnsupportedMediaTypeException();
    }
    if (!request.queryParamMap().isEmpty()) {
      throw new BadRequestException();
    }

    return request.body(Summary.class);
  }

  @JsonDeserialize(using = SummaryDeserializer.class)
  private record Summary(int count, long checksum) {}

  /** Validate and sum the IDs in one pass over the buffered request body. */
  private static final class SummaryDeserializer extends JsonDeserializer<Summary> {
    @Override
    public Summary deserialize(JsonParser parser, DeserializationContext context) throws IOException {
      if (!parser.isExpectedStartObjectToken()) {
        throw new BadRequestException();
      }

      Summary summary = null;
      while (parser.nextToken() != JsonToken.END_OBJECT) {
        final var name = parser.currentName();
        parser.nextToken();
        if (!"items".equals(name)) {
          parser.skipChildren();
        } else if (summary != null || !parser.isExpectedStartArrayToken()) {
          throw new BadRequestException();
        } else {
          summary = readItems(parser);
        }
      }
      if (summary == null) {
        throw new BadRequestException();
      }
      return summary;
    }

    private static Summary readItems(JsonParser parser) throws IOException {
      int count = 0;
      long checksum = 0;
      while (parser.nextToken() != JsonToken.END_ARRAY) {
        if (count == ITEM_COUNT || !parser.isExpectedStartObjectToken()) {
          throw new BadRequestException();
        }
        checksum += readItemId(parser);
        count++;
      }
      if (count != ITEM_COUNT) {
        throw new BadRequestException();
      }
      return new Summary(count, checksum);
    }

    private static int readItemId(JsonParser parser) throws IOException {
      int id = -1;
      while (parser.nextToken() != JsonToken.END_OBJECT) {
        final var name = parser.currentName();
        final var token = parser.nextToken();
        if (!"id".equals(name)) {
          parser.skipChildren();
          continue;
        }
        if (id != -1) {
          throw new BadRequestException();
        }
        if (token == JsonToken.VALUE_NUMBER_INT) {
          id = parser.getIntValue();
        } else if (token == JsonToken.VALUE_NUMBER_FLOAT) {
          try {
            id = parser.getDecimalValue().intValueExact();
          } catch (ArithmeticException failure) {
            throw new BadRequestException(failure);
          }
        } else {
          throw new BadRequestException();
        }
        if (id < 0 || id > MAX_ID) {
          throw new BadRequestException();
        }
      }
      if (id < 0) {
        throw new BadRequestException();
      }
      return id;
    }
  }

  private static boolean isJson(MediaType mediaType) {
    final var type = mediaType.value();
    return MediaType.APPLICATION_JSON.equals(mediaType)
        || type.equals("text/x-json")
        || type.equals("application/jsonrequest")
        || type.endsWith("+json");
  }

  private static Map<String, Object> uploadSummary(Request request)
      throws IOException, NoSuchAlgorithmException {
    if (!MediaType.MULTIPART_FORM_DATA.equals(mediaType(request))) {
      throw new UnsupportedMediaTypeException();
    }

    final var files =
        request.files("file").stream().filter(file -> !file.fileName().isEmpty()).toList();
    if (files.size() != 1) {
      throw new BadRequestException();
    }
    try {
      if (!request.formParams("file").isEmpty()) {
        throw new BadRequestException();
      }
    } catch (UnsupportedMediaTypeException failure) {
      // The request media type is valid. An unsupported field makes the multipart body invalid.
      throw new BadRequestException(failure);
    }

    final var sha = MessageDigest.getInstance("SHA-256");
    int first = -1;
    int last = -1;
    try (final var content = files.getFirst().content()) {
      final var buffer = new byte[UPLOAD_BUFFER_SIZE];
      int n;
      while ((n = content.read(buffer)) != -1) {
        if (n == 0) {
          continue;
        }
        if (first < 0) {
          first = Byte.toUnsignedInt(buffer[0]);
        }
        last = Byte.toUnsignedInt(buffer[n - 1]);
        sha.update(buffer, 0, n);
      }
    }

    final var digest = sha.digest();
    final var result = new LinkedHashMap<String, Object>();
    result.put("first_byte", first < 0 ? null : first);
    result.put("last_byte", last < 0 ? null : last);
    result.put("checksum", HexFormat.of().formatHex(digest));

    return result;
  }

  private static MediaType mediaType(Request request) {
    final var header = request.header(HttpHeaders.CONTENT_TYPE.value()).orElse("");
    final var parameterStart = header.indexOf(';');
    final var type = parameterStart < 0 ? header : header.substring(0, parameterStart);

    try {
      return MediaType.of(type.trim());
    } catch (IllegalArgumentException failure) {
      throw new UnsupportedMediaTypeException(failure);
    }
  }

  /** Jackson codec for JSON handling. */
  private static final class JsonCodec implements Codec {
    private final JsonMapper mapper =
        JsonMapper.builder().enable(FAIL_ON_TRAILING_TOKENS, USE_BIG_DECIMAL_FOR_FLOATS).build();

    @Override
    public <T> T read(byte[] source, Class<T> type) throws IOException {
      try {
        final var value = mapper.readValue(source, type);
        if (value == null) {
          throw new BadRequestException();
        }
        return value;
      } catch (JsonProcessingException failure) {
        throw new BadRequestException(failure);
      }
    }

    @Override
    public byte[] write(Object value) throws JsonProcessingException {
      return mapper.writeValueAsBytes(value);
    }
  }
}
