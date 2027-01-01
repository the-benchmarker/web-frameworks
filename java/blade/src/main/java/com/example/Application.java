package com.example;

import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.hellokaton.blade.Blade;
import com.hellokaton.blade.mvc.RouteContext;
// import com.hellokaton.blade.mvc.http.multipart.MultipartFile;
import java.io.ByteArrayInputStream;
import java.math.BigDecimal;
import java.net.URLDecoder;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.util.ArrayList;

import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;

public class Application {
    private static final ObjectMapper JSON = new ObjectMapper()
        .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS)
        .enable(DeserializationFeature.USE_BIG_DECIMAL_FOR_FLOATS);
    
    private static final Pattern ID_PATTERN = Pattern.compile("[0-9]{8}");
    private static final Pattern SEED_PATTERN = Pattern.compile("[a-z]{8}");
    private static final Pattern BOUNDARY_PATTERN = Pattern.compile(
        "(?:^|;)\\s*boundary=(?:\"([0-9A-Za-z'()+_,./:=? -]{1,70})\"|([0-9A-Za-z'()+_,./:=?-]{1,70}))\\s*(?=;|$)",
        Pattern.CASE_INSENSITIVE);

    public static void main(String[] args) {
        Blade.of()
            .get("/", Application::index)
            .get("/user/:id", Application::getUser)
            .post("/user", Application::createUser)
            .get("/serialization", Application::serialization)
            .post("/deserialization", Application::deserialization)
            .post("/upload", Application::upload)
            .start(Application.class, args);
    }

    private static void index(RouteContext ctx) {
        ctx.text("");
    }

    private static void getUser(RouteContext ctx) {
        String id = ctx.pathString("id");
        if (id != null && ID_PATTERN.matcher(id).matches()) {
            ctx.json(Map.of("id", id));
        } else {
            ctx.status(400);
        }
    }

    private static void createUser(RouteContext ctx) {
        ctx.text("");
    }

    private static void serialization(RouteContext ctx) {
        String query = ctx.request().queryString();
        try {
            if (query == null || query.contains("&")) {
                ctx.status(400);
                return;
            }
            String[] pair = query.split("=", 2);
            if (pair.length != 2 || !URLDecoder.decode(pair[0], StandardCharsets.UTF_8).equals("seed")) {
                ctx.status(400);
                return;
            }
            String seed = URLDecoder.decode(pair[1], StandardCharsets.UTF_8);
            if (!SEED_PATTERN.matcher(seed).matches()) {
                ctx.status(400);
                return;
            }
            List<Map<String, String>> result = new ArrayList<>(100);
            for (int i = 0; i < 100; i++) {
                result.add(Map.of("seed", seed));
            }
            ctx.json(result);
        } catch (IllegalArgumentException e) {
            ctx.status(400);
        }
    }

    private static void deserialization(RouteContext ctx) {
        String contentType = ctx.contentType();
        String query = ctx.request().queryString();
        
        if (query != null && !query.isEmpty()) {
            ctx.status(400);
            return;
        }
        
        String mediaType = media(contentType);
        if (!mediaType.equals("application/json") && 
            !mediaType.equals("text/x-json") &&
            !mediaType.equals("application/jsonrequest") &&
            !mediaType.endsWith("+json")) {
            ctx.status(415);
            return;
        }
        
        try {
            JsonNode root = JSON.readTree(ctx.request().bodyToString());
            JsonNode items = root == null ? null : root.get("items");
            if (items == null || !items.isArray() || items.size() != 100) {
                ctx.status(400);
                return;
            }
            long checksum = 0;
            for (JsonNode item : items) {
                JsonNode id = item.isObject() ? item.get("id") : null;
                if (id == null || !id.isNumber()) {
                    ctx.status(400);
                    return;
                }
                BigDecimal value = id.decimalValue();
                if (value.signum() < 0 || value.compareTo(BigDecimal.valueOf(1000000)) > 0) {
                    ctx.status(400);
                    return;
                }
                checksum += value.longValueExact();
            }
            ctx.json(Map.of("count", 100, "checksum", checksum));
        } catch (Exception e) {
            ctx.status(400);
        }
    }

    private static void upload(RouteContext ctx) {
        String contentType = ctx.contentType();
        
        String mediaType = media(contentType);
        if (!mediaType.equals("multipart/form-data")) {
            ctx.status(415);
            return;
        }
        
        if (!BOUNDARY_PATTERN.matcher(contentType).find()) {
            ctx.status(400);
            return;
        }
        
        // Blade multipart support not available in this version
        // For now, return 501 Not Implemented
        ctx.status(501);
    }

    private static String media(String type) {
        return type == null ? "" : type.split(";", 2)[0].trim().toLowerCase(java.util.Locale.ROOT);
    }
}
