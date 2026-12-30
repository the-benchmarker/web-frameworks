package benchmark.vertx4web;

import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import io.vertx.core.AbstractVerticle;
import io.vertx.core.Promise;
import io.vertx.core.buffer.Buffer;
import io.vertx.core.http.HttpMethod;
import io.vertx.ext.web.Router;
import io.vertx.ext.web.RoutingContext;
import io.vertx.ext.web.handler.BodyHandler;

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
        Router router = Router.router(vertx);

        router.get("/").handler(RoutingContext::end);
        router.post("/user").handler(RoutingContext::end);
        router.get("/user/:userId").handler(this::getUser);
        router.get("/serialization").handler(this::serialization);
        router.post("/deserialization").handler(BodyHandler.create()).handler(this::deserialization);
        router.post("/upload").handler(BodyHandler.create()).handler(this::upload);

        vertx
                .createHttpServer()
                .requestHandler(router)
                .listen(3000)
                .onFailure(onReady::fail)
                .onSuccess(server -> onReady.complete());
    }

    private void getUser(RoutingContext ctx) {
        String id = ctx.pathParam("userId");
        if (id != null && ID_PATTERN.matcher(id).matches()) {
            String json = "{\"id\":\"" + id + "\"}";
            ctx.response()
                    .putHeader("Content-Type", "application/json")
                    .end(json);
        } else {
            ctx.response().setStatusCode(400).end();
        }
    }

    private void serialization(RoutingContext ctx) {
        String query = ctx.request().query();
        try {
            if (query == null || query.contains("&")) {
                ctx.response().setStatusCode(400).end();
                return;
            }
            String[] pair = query.split("=", 2);
            if (pair.length != 2 || !URLDecoder.decode(pair[0], StandardCharsets.UTF_8).equals("seed")) {
                ctx.response().setStatusCode(400).end();
                return;
            }
            String seed = URLDecoder.decode(pair[1], StandardCharsets.UTF_8);
            if (!SEED_PATTERN.matcher(seed).matches()) {
                ctx.response().setStatusCode(400).end();
                return;
            }
            List<Map<String, String>> result = new ArrayList<>(100);
            for (int i = 0; i < 100; i++) {
                result.add(Map.of("seed", seed));
            }
            String json = JSON.writeValueAsString(result);
            ctx.response()
                    .putHeader("Content-Type", "application/json")
                    .end(json);
        } catch (Exception e) {
            ctx.response().setStatusCode(400).end();
        }
    }

    private void deserialization(RoutingContext ctx) {
        String contentType = ctx.request().getHeader("Content-Type");
        String mediaType = media(contentType);
        if (!mediaType.equals("application/json") && 
            !mediaType.equals("text/x-json") &&
            !mediaType.equals("application/jsonrequest") &&
            !mediaType.endsWith("+json")) {
            ctx.response().setStatusCode(415).end();
            return;
        }
        
        try {
            Buffer body = ctx.body().buffer();
            JsonNode root = JSON.readTree(body.getBytes());
            JsonNode items = root == null ? null : root.get("items");
            if (items == null || !items.isArray() || items.size() != 100) {
                ctx.response().setStatusCode(400).end();
                return;
            }
            long checksum = 0;
            for (JsonNode item : items) {
                JsonNode id = item.isObject() ? item.get("id") : null;
                if (id == null || !id.isNumber()) {
                    ctx.response().setStatusCode(400).end();
                    return;
                }
                BigDecimal value = id.decimalValue();
                if (value.signum() < 0 || value.compareTo(BigDecimal.valueOf(1000000)) > 0) {
                    ctx.response().setStatusCode(400).end();
                    return;
                }
                checksum += value.longValueExact();
            }
            String json = JSON.writeValueAsString(Map.of("count", 100, "checksum", checksum));
            ctx.response()
                    .putHeader("Content-Type", "application/json")
                    .end(json);
        } catch (Exception e) {
            ctx.response().setStatusCode(400).end();
        }
    }

    private void upload(RoutingContext ctx) {
        // Vert.x Web has multipart support but need to implement
        ctx.response().setStatusCode(501).end();
    }

    private static String media(String type) {
        return type == null ? "" : type.split(";", 2)[0].trim().toLowerCase(java.util.Locale.ROOT);
    }
}
