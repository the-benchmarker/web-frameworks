package benchmark;

import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import io.jooby.Jooby;
import io.jooby.ServerOptions;
import io.jooby.StatusCode;
import io.jooby.netty.NettyServer;

import java.io.InputStream;
import java.math.BigDecimal;
import java.net.URLDecoder;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;

import static io.jooby.ExecutionMode.EVENT_LOOP;

public class App extends Jooby {
  
  private static final ObjectMapper JSON = new ObjectMapper()
      .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS)
      .enable(DeserializationFeature.USE_BIG_DECIMAL_FOR_FLOATS);
  
  private static final Pattern ID_PATTERN = Pattern.compile("[0-9]{8}");
  private static final Pattern SEED_PATTERN = Pattern.compile("[a-z]{8}");
  private static final Pattern BOUNDARY_PATTERN = Pattern.compile(
      "(?:^|;)\\s*boundary=(?:\"([0-9A-Za-z'()+_,./:=? -]{1,70})\"|([0-9A-Za-z'()+_,./:=?-]{1,70}))\\s*(?=;|$)",
      Pattern.CASE_INSENSITIVE);

  {
    get("/", ctx -> "");
    
    get("/user/{id}", ctx -> {
      String id = ctx.path("id").value();
      if (id != null && ID_PATTERN.matcher(id).matches()) {
        ctx.setResponseHeader("Content-Type", "application/json");
        return JSON.writeValueAsString(Map.of("id", id));
      }
      return StatusCode.BAD_REQUEST;
    });
    
    post("/user", ctx -> "");
    
    get("/serialization", ctx -> {
      String seed = ctx.query("seed").value();
      if (seed == null || !SEED_PATTERN.matcher(seed).matches()) {
        return StatusCode.BAD_REQUEST;
      }
      List<Map<String, String>> result = new ArrayList<>(100);
      for (int i = 0; i < 100; i++) {
        result.add(Map.of("seed", seed));
      }
      ctx.setResponseHeader("Content-Type", "application/json");
      return JSON.writeValueAsString(result);
    });
    
    post("/deserialization", ctx -> {
      String contentType = ctx.header("Content-Type").value("");
      String query = ctx.queryString();
      
      if (query != null && !query.isEmpty()) {
        return StatusCode.BAD_REQUEST;
      }
      
      String mediaType = media(contentType);
      if (!mediaType.equals("application/json") && 
          !mediaType.equals("text/x-json") &&
          !mediaType.equals("application/jsonrequest") &&
          !mediaType.endsWith("+json")) {
        return StatusCode.UNSUPPORTED_MEDIA_TYPE;
      }
      
      try {
        String body = ctx.body().value();
        if (body == null || body.isEmpty()) {
          return StatusCode.BAD_REQUEST;
        }
        InputStream input = new java.io.ByteArrayInputStream(body.getBytes(StandardCharsets.UTF_8));
        JsonNode root = JSON.readTree(input);
        JsonNode items = root == null ? null : root.get("items");
        if (items == null || !items.isArray() || items.size() != 100) {
          return StatusCode.BAD_REQUEST;
        }
        long checksum = 0;
        for (JsonNode item : items) {
          JsonNode id = item.isObject() ? item.get("id") : null;
          if (id == null || !id.isNumber()) {
            return StatusCode.BAD_REQUEST;
          }
          BigDecimal value = id.decimalValue();
          if (value.signum() < 0 || value.compareTo(BigDecimal.valueOf(1000000)) > 0) {
            return StatusCode.BAD_REQUEST;
          }
          checksum += value.longValueExact();
        }
        ctx.setResponseHeader("Content-Type", "application/json");
        return JSON.writeValueAsString(Map.of("count", 100, "checksum", checksum));
      } catch (Exception e) {
        return StatusCode.BAD_REQUEST;
      }
    });
    
    post("/upload", ctx -> {
      String contentType = ctx.header("Content-Type").value("");
      
      String mediaType = media(contentType);
      if (!mediaType.equals("multipart/form-data")) {
        return StatusCode.UNSUPPORTED_MEDIA_TYPE;
      }
      
      if (!BOUNDARY_PATTERN.matcher(contentType).find()) {
        return StatusCode.BAD_REQUEST;
      }
      
      // Jooby has multipart support but need to check if it's included
      // For now, return 501
      return StatusCode.NOT_IMPLEMENTED;
    });
  }

  public static void main(String[] args) {
    var options = new ServerOptions().setPort(3000).setDefaultHeaders(false);
    runApp(args, new NettyServer(options), EVENT_LOOP, App::new);
  }
  
  private static String media(String type) {
    return type == null ? "" : type.split(";", 2)[0].trim().toLowerCase(java.util.Locale.ROOT);
  }
}
