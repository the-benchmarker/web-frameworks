package benchmark.rapidoid;

import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import org.rapidoid.config.Conf;
import org.rapidoid.http.MediaType;
import org.rapidoid.http.Req;
import org.rapidoid.http.Resp;
import org.rapidoid.setup.App;
import org.rapidoid.setup.On;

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

public class Main {
  
  private static final ObjectMapper JSON = new ObjectMapper()
      .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS)
      .enable(DeserializationFeature.USE_BIG_DECIMAL_FOR_FLOATS);
  
  private static final Pattern ID_PATTERN = Pattern.compile("[0-9]{8}");
  private static final Pattern SEED_PATTERN = Pattern.compile("[a-z]{8}");
  private static final Pattern BOUNDARY_PATTERN = Pattern.compile(
      "(?:^|;)\\s*boundary=(?:\"([0-9A-Za-z'()+_,./:=? -]{1,70})\"|([0-9A-Za-z'()+_,./:=?-]{1,70}))\\s*(?=;|$)",
      Pattern.CASE_INSENSITIVE);

  public static void main(String[] args) {
    App.run(args);

    Conf.HTTP.set("maxPipeline", 128);
    Conf.HTTP.set("timeout", 0);
    Conf.HTTP.sub("mandatoryHeaders").set("connection", false);

    On.port(3000);

    setupHandlers();
  }

  private static void setupHandlers() {
    On.get("/").managed(false).contentType(MediaType.TEXT_PLAIN).serve("");
    
    On.get("/user/{id}").managed(false).json((req, resp) -> {
      String id = req.param("id");
      if (id != null && ID_PATTERN.matcher(id).matches()) {
        resp.json(Map.of("id", id));
      } else {
        resp.code(400);
      }
    });
    
    On.post("/user").managed(false).contentType(MediaType.TEXT_PLAIN).serve("");
    
    On.get("/serialization").managed(false).json((req, resp) -> {
      String query = req.query();
      try {
        if (query == null || query.contains("&")) {
          resp.code(400);
          return;
        }
        String[] pair = query.split("=", 2);
        if (pair.length != 2 || !URLDecoder.decode(pair[0], StandardCharsets.UTF_8).equals("seed")) {
          resp.code(400);
          return;
        }
        String seed = URLDecoder.decode(pair[1], StandardCharsets.UTF_8);
        if (!SEED_PATTERN.matcher(seed).matches()) {
          resp.code(400);
          return;
        }
        List<Map<String, String>> result = new ArrayList<>(100);
        for (int i = 0; i < 100; i++) {
          result.add(Map.of("seed", seed));
        }
        resp.json(result);
      } catch (Exception e) {
        resp.code(400);
      }
    });
    
    On.post("/deserialization").managed(false).json((req, resp) -> {
      String contentType = req.header("Content-Type");
      String query = req.query();
      
      if (query != null && !query.isEmpty()) {
        resp.code(400);
        return;
      }
      
      String mediaType = media(contentType);
      if (!mediaType.equals("application/json") && 
          !mediaType.equals("text/x-json") &&
          !mediaType.equals("application/jsonrequest") &&
          !mediaType.endsWith("+json")) {
        resp.code(415);
        return;
      }
      
      try {
        InputStream input = req.input();
        JsonNode root = JSON.readTree(input);
        JsonNode items = root == null ? null : root.get("items");
        if (items == null || !items.isArray() || items.size() != 100) {
          resp.code(400);
          return;
        }
        long checksum = 0;
        for (JsonNode item : items) {
          JsonNode id = item.isObject() ? item.get("id") : null;
          if (id == null || !id.isNumber()) {
            resp.code(400);
            return;
          }
          BigDecimal value = id.decimalValue();
          if (value.signum() < 0 || value.compareTo(BigDecimal.valueOf(1000000)) > 0) {
            resp.code(400);
            return;
          }
          checksum += value.longValueExact();
        }
        resp.json(Map.of("count", 100, "checksum", checksum));
      } catch (Exception e) {
        resp.code(400);
      }
    });
    
    On.post("/upload").managed(false).json((req, resp) -> {
      String contentType = req.header("Content-Type");
      
      String mediaType = media(contentType);
      if (!mediaType.equals("multipart/form-data")) {
        resp.code(415);
        return;
      }
      
      if (!BOUNDARY_PATTERN.matcher(contentType).find()) {
        resp.code(400);
        return;
      }
      
      // Rapidoid has multipart support but need to implement
      resp.code(501);
    });
  }

  private static String media(String type) {
    return type == null ? "" : type.split(";", 2)[0].trim().toLowerCase(java.util.Locale.ROOT);
  }
}
