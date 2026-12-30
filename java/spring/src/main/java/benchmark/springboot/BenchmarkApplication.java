package benchmark.springboot;

import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import org.springframework.boot.SpringApplication;
import org.springframework.boot.autoconfigure.SpringBootApplication;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;
import org.springframework.web.multipart.MultipartFile;

import java.io.InputStream;
import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;

@SpringBootApplication
public class BenchmarkApplication {
  
  private static final ObjectMapper JSON = new ObjectMapper()
      .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS)
      .enable(DeserializationFeature.USE_BIG_DECIMAL_FOR_FLOATS);
  
  private static final Pattern ID_PATTERN = Pattern.compile("[0-9]{8}");
  private static final Pattern SEED_PATTERN = Pattern.compile("[a-z]{8}");
  private static final Pattern BOUNDARY_PATTERN = Pattern.compile(
      "(?:^|;)\\s*boundary=(?:\"([0-9A-Za-z'()+_,./:=? -]{1,70})\"|([0-9A-Za-z'()+_,./:=?-]{1,70}))\\s*(?=;|$)",
      Pattern.CASE_INSENSITIVE);

  public static void main(String[] args) {
    SpringApplication.run(BenchmarkApplication.class, args);
  }

  @RestController
  public class BenchmarkController {
    @GetMapping("/")
    public void root() {}

    @GetMapping("/user/{id}")
    public ResponseEntity<Map<String, String>> userId(@PathVariable String id) {
      if (id != null && ID_PATTERN.matcher(id).matches()) {
        return ResponseEntity.ok(Map.of("id", id));
      }
      return ResponseEntity.badRequest().build();
    }

    @PostMapping("/user")
    public void user() {}

    @GetMapping("/serialization")
    public ResponseEntity<List<Map<String, String>>> serialization(@RequestParam(required = false) String seed) {
      if (seed == null || !SEED_PATTERN.matcher(seed).matches()) {
        return ResponseEntity.badRequest().build();
      }
      List<Map<String, String>> result = new ArrayList<>(100);
      for (int i = 0; i < 100; i++) {
        result.add(Map.of("seed", seed));
      }
      return ResponseEntity.ok(result);
    }

    @PostMapping(value = "/deserialization", consumes = {"application/json", "text/x-json", "application/jsonrequest", "application/*+json"})
    public ResponseEntity<Map<String, Object>> deserialization(@RequestBody(required = false) byte[] body) {
      if (body == null || body.length == 0) {
        return ResponseEntity.badRequest().build();
      }
      
      try {
        JsonNode root = JSON.readTree(body);
        JsonNode items = root == null ? null : root.get("items");
        if (items == null || !items.isArray() || items.size() != 100) {
          return ResponseEntity.badRequest().build();
        }
        long checksum = 0;
        for (JsonNode item : items) {
          JsonNode id = item.isObject() ? item.get("id") : null;
          if (id == null || !id.isNumber()) {
            return ResponseEntity.badRequest().build();
          }
          BigDecimal value = id.decimalValue();
          if (value.signum() < 0 || value.compareTo(BigDecimal.valueOf(1000000)) > 0) {
            return ResponseEntity.badRequest().build();
          }
          checksum += value.longValueExact();
        }
        var result = new LinkedHashMap<String, Object>();
        result.put("count", 100);
        result.put("checksum", checksum);
        return ResponseEntity.ok(result);
      } catch (Exception e) {
        return ResponseEntity.badRequest().build();
      }
    }

    @PostMapping("/upload")
    public ResponseEntity<Map<String, Object>> upload(@RequestParam(required = false) MultipartFile file) {
      // Spring has multipart support but need to implement
      return ResponseEntity.status(HttpStatus.NOT_IMPLEMENTED).build();
    }
  }
}
