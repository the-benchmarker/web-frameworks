package org.apache.struts.benchmarker.example;

import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import org.apache.struts2.result.PlainResult;
import org.apache.struts2.ServletActionContext;

import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import java.io.IOException;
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

public class UserAction {

    private static final ObjectMapper JSON = new ObjectMapper()
        .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS)
        .enable(DeserializationFeature.USE_BIG_DECIMAL_FOR_FLOATS);
    
    private static final Pattern ID_PATTERN = Pattern.compile("[0-9]{8}");
    private static final Pattern SEED_PATTERN = Pattern.compile("[a-z]{8}");
    private static final Pattern BOUNDARY_PATTERN = Pattern.compile(
        "(?:^|;)\\s*boundary=(?:\"([0-9A-Za-z'()+_,./:=? -]{1,70})\"|([0-9A-Za-z'()+_,./:=?-]{1,70}))\\s*(?=;|$)",
        Pattern.CASE_INSENSITIVE);

    private String id;

    public PlainResult execute() {
        return response -> response.write("");
    }

    public PlainResult index() {
        return response -> response.write("");
    }

    public PlainResult view() {
        if (id != null && ID_PATTERN.matcher(id).matches()) {
            return response -> {
                String json = "{\"id\":\"" + id + "\"}";
                response.setContentType("application/json");
                response.write(json);
            };
        }
        HttpServletResponse servletResponse = ServletActionContext.getResponse();
        servletResponse.setStatus(400);
        return response -> {};
    }

    public PlainResult create() {
        return response -> response.write("");
    }

    public PlainResult serialization() {
        HttpServletRequest request = ServletActionContext.getRequest();
        String query = request.getQueryString();
        try {
            if (query == null || query.contains("&")) {
                HttpServletResponse servletResponse = ServletActionContext.getResponse();
                servletResponse.setStatus(400);
                return response -> {};
            }
            String[] pair = query.split("=", 2);
            if (pair.length != 2 || !URLDecoder.decode(pair[0], StandardCharsets.UTF_8).equals("seed")) {
                HttpServletResponse servletResponse = ServletActionContext.getResponse();
                servletResponse.setStatus(400);
                return response -> {};
            }
            String seed = URLDecoder.decode(pair[1], StandardCharsets.UTF_8);
            if (!SEED_PATTERN.matcher(seed).matches()) {
                HttpServletResponse servletResponse = ServletActionContext.getResponse();
                servletResponse.setStatus(400);
                return response -> {};
            }
            List<Map<String, String>> result = new ArrayList<>(100);
            for (int i = 0; i < 100; i++) {
                result.add(Map.of("seed", seed));
            }
            return response -> {
                String json = JSON.writeValueAsString(result);
                response.setContentType("application/json");
                response.write(json);
            };
        } catch (Exception e) {
            HttpServletResponse servletResponse = ServletActionContext.getResponse();
            servletResponse.setStatus(400);
            return response -> {};
        }
    }

    public PlainResult deserialization() {
        HttpServletRequest request = ServletActionContext.getRequest();
        String contentType = request.getContentType();
        String query = request.getQueryString();
        
        if (query != null && !query.isEmpty()) {
            HttpServletResponse servletResponse = ServletActionContext.getResponse();
            servletResponse.setStatus(400);
            return response -> {};
        }
        
        String mediaType = media(contentType);
        if (!mediaType.equals("application/json") && 
            !mediaType.equals("text/x-json") &&
            !mediaType.equals("application/jsonrequest") &&
            !mediaType.endsWith("+json")) {
            HttpServletResponse servletResponse = ServletActionContext.getResponse();
            servletResponse.setStatus(415);
            return response -> {};
        }
        
        try {
            InputStream input = request.getInputStream();
            JsonNode root = JSON.readTree(input);
            JsonNode items = root == null ? null : root.get("items");
            if (items == null || !items.isArray() || items.size() != 100) {
                HttpServletResponse servletResponse = ServletActionContext.getResponse();
                servletResponse.setStatus(400);
                return response -> {};
            }
            long checksum = 0;
            for (JsonNode item : items) {
                JsonNode id = item.isObject() ? item.get("id") : null;
                if (id == null || !id.isNumber()) {
                    HttpServletResponse servletResponse = ServletActionContext.getResponse();
                    servletResponse.setStatus(400);
                    return response -> {};
                }
                BigDecimal value = id.decimalValue();
                if (value.signum() < 0 || value.compareTo(BigDecimal.valueOf(1000000)) > 0) {
                    HttpServletResponse servletResponse = ServletActionContext.getResponse();
                    servletResponse.setStatus(400);
                    return response -> {};
                }
                checksum += value.longValueExact();
            }
            return response -> {
                String json = JSON.writeValueAsString(Map.of("count", 100, "checksum", checksum));
                response.setContentType("application/json");
                response.write(json);
            };
        } catch (Exception e) {
            HttpServletResponse servletResponse = ServletActionContext.getResponse();
            servletResponse.setStatus(400);
            return response -> {};
        }
    }

    public PlainResult upload() {
        // Struts2 multipart handling is complex, return 501 for now
        HttpServletResponse servletResponse = ServletActionContext.getResponse();
        servletResponse.setStatus(501);
        return response -> {};
    }

    public void setId(String id) {
        this.id = id;
    }

    private static String media(String type) {
        return type == null ? "" : type.split(";", 2)[0].trim().toLowerCase(java.util.Locale.ROOT);
    }
}
