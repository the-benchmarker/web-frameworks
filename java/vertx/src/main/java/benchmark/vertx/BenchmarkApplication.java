package benchmark.vertx;

import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import io.vertx.core.AbstractVerticle;
import io.vertx.core.Promise;
import io.vertx.core.VertxOptions;
import io.vertx.core.buffer.Buffer;
import io.vertx.core.http.HttpMethod;
import io.vertx.core.http.HttpServerRequest;
import io.vertx.core.http.HttpServerResponse;

import java.io.ByteArrayInputStream;
import java.math.BigDecimal;
import java.net.URLDecoder;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;

import static io.vertx.core.http.HttpMethod.GET;

public class BenchmarkApplication extends AbstractVerticle {
    
    private static final ObjectMapper JSON = new ObjectMapper()
        .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS)
        .enable(DeserializationFeature.USE_BIG_DECIMAL_FOR_FLOATS);
    
    private static final Pattern ID_PATTERN = Pattern.compile("[0-9]{8}");
    private static final Pattern SEED_PATTERN = Pattern.compile("[a-z]{8}");
    private static final Pattern BOUNDARY_PATTERN = Pattern.compile(
        "(?:^|;)\\s*boundary=(?:\"([0-9A-Za-z'()+_,./:=? -]{1,70})\"|([0-9A-Za-z'()+_,./:=?-]{1,70}))\\s*(?=;|$)",
        Pattern.CASE_INSENSITIVE);

    @Override
    public void start(Promise<Void> onReady) {
        vertx
                .createHttpServer()
                .requestHandler(this::handleRequests)
                .listen(3000)
                .onFailure(onReady::fail)
                .onSuccess(server -> onReady.complete());
    }

    private void handleRequests(HttpServerRequest request) {
        try {
            if (request.method() == GET) {
                if (request.path().equals("/")) {
                    request.response().end();
                } else if (request.path().startsWith("/user/")) {
                    String id = request.path().substring(6);
                    if (id != null && ID_PATTERN.matcher(id).matches()) {
                        String json = "{\"id\":\"" + id + "\"}";
                        request.response()
                                .putHeader("Content-Type", "application/json")
                                .end(json);
                    } else {
                        request.response().setStatusCode(400).end();
                    }
                } else if (request.path().equals("/serialization") || request.path().startsWith("/serialization?")) {
                    String query = request.query();
                    if (query == null || query.contains("&")) {
                        request.response().setStatusCode(400).end();
                        return;
                    }
                    String[] pair = query.split("=", 2);
                    if (pair.length != 2 || !URLDecoder.decode(pair[0], StandardCharsets.UTF_8).equals("seed")) {
                        request.response().setStatusCode(400).end();
                        return;
                    }
                    String seed = URLDecoder.decode(pair[1], StandardCharsets.UTF_8);
                    if (!SEED_PATTERN.matcher(seed).matches()) {
                        request.response().setStatusCode(400).end();
                        return;
                    }
                    List<Map<String, String>> result = new ArrayList<>(100);
                    for (int i = 0; i < 100; i++) {
                        result.add(Map.of("seed", seed));
                    }
                    String json = JSON.writeValueAsString(result);
                    request.response()
                            .putHeader("Content-Type", "application/json")
                            .end(json);
                } else {
                    request.response().setStatusCode(404).end();
                }
            } else if (request.method() == HttpMethod.POST) {
                if (request.path().equals("/user")) {
                    request.response().end();
                } else if (request.path().equals("/deserialization")) {
                    String contentType = request.getHeader("Content-Type");
                    String mediaType = media(contentType);
                    if (!mediaType.equals("application/json") && 
                        !mediaType.equals("text/x-json") &&
                        !mediaType.equals("application/jsonrequest") &&
                        !mediaType.endsWith("+json")) {
                        request.response().setStatusCode(415).end();
                        return;
                    }
                    
                    request.body().onSuccess(buffer -> {
                        try {
                            JsonNode root = JSON.readTree(buffer.getBytes());
                            JsonNode items = root == null ? null : root.get("items");
                            if (items == null || !items.isArray() || items.size() != 100) {
                                request.response().setStatusCode(400).end();
                                return;
                            }
                            long checksum = 0;
                            for (JsonNode item : items) {
                                JsonNode id = item.isObject() ? item.get("id") : null;
                                if (id == null || !id.isNumber()) {
                                    request.response().setStatusCode(400).end();
                                    return;
                                }
                                BigDecimal value = id.decimalValue();
                                if (value.signum() < 0 || value.compareTo(BigDecimal.valueOf(1000000)) > 0) {
                                    request.response().setStatusCode(400).end();
                                    return;
                                }
                                checksum += value.longValueExact();
                            }
                            String json = JSON.writeValueAsString(Map.of("count", 100, "checksum", checksum));
                            request.response()
                                    .putHeader("Content-Type", "application/json")
                                    .end(json);
                        } catch (Exception e) {
                            request.response().setStatusCode(400).end();
                        }
                    }).onFailure(e -> request.response().setStatusCode(400).end());
                } else if (request.path().equals("/upload")) {
                    // Vert.x has multipart support but need to implement
                    request.response().setStatusCode(501).end();
                } else {
                    request.response().setStatusCode(404).end();
                }
            } else {
                request.response().setStatusCode(405).end();
            }
        } catch (Exception e) {
            request.response().setStatusCode(500).end();
        }
    }

    private static String media(String type) {
        return type == null ? "" : type.split(";", 2)[0].trim().toLowerCase(java.util.Locale.ROOT);
    }
}
