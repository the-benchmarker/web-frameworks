import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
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

public final class Contract {
    private static final ObjectMapper JSON = new ObjectMapper()
        .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS)
        .enable(DeserializationFeature.USE_BIG_DECIMAL_FOR_FLOATS);
    private static final Pattern ID = Pattern.compile("[0-9]{8}");
    private static final Pattern SEED = Pattern.compile("[a-z]{8}");
    private static final Pattern BOUNDARY = Pattern.compile(
        "(?:^|;)\\s*boundary=(?:\"([0-9A-Za-z'()+_,./:=? -]{1,70})\"|([0-9A-Za-z'()+_,./:=?-]{1,70}))\\s*(?=;|$)",
        Pattern.CASE_INSENSITIVE);

    public static final class Reply {
        private final int status; private final String contentType; private final byte[] body;
        public Reply(int status, String contentType, byte[] body) {
            this.status = status; this.contentType = contentType; this.body = body;
        }
        public int status() { return status; }
        public String contentType() { return contentType; }
        public byte[] body() { return body; }
    }
    @FunctionalInterface public interface Source { InputStream open() throws Exception; }
    @FunctionalInterface public interface Parts { List<Upload> read() throws Exception; }
    public static final class Upload {
        private final String name, filename; private final Source source;
        public Upload(String name, String filename, Source source) { 
            this.name = name; this.filename = filename; this.source = source; 
        }
        public String name() { return name; } 
        public String filename() { return filename; } 
        public Source source() { return source; }
    }

    public static Reply empty(int status) { return new Reply(status, null, new byte[0]); }
    private static Reply json(Object value) {
        try { return new Reply(200, "application/json", JSON.writeValueAsBytes(value)); }
        catch (Exception e) { throw new IllegalStateException(e); }
    }
    private static String media(String type) {
        return type == null ? "" : type.split(";", 2)[0].trim().toLowerCase(java.util.Locale.ROOT);
    }
    public static Reply user(String id) {
        return id != null && ID.matcher(id).matches() ? json(Map.of("id", id)) : empty(400);
    }
    public static Reply serialize(String query) {
        try {
            if (query == null || query.contains("&")) return empty(400);
            String[] pair = query.split("=", 2);
            if (pair.length != 2 || !URLDecoder.decode(pair[0], StandardCharsets.UTF_8).equals("seed")) return empty(400);
            String seed = URLDecoder.decode(pair[1], StandardCharsets.UTF_8);
            if (!SEED.matcher(seed).matches()) return empty(400);
            List<Map<String, String>> result = new ArrayList<>(100);
            for (int i = 0; i < 100; i++) result.add(Map.of("seed", seed));
            return json(result);
        } catch (IllegalArgumentException e) { return empty(400); }
    }
    public static Reply deserialize(String type, String query, InputStream input) {
        String m = media(type);
        if (!m.equals("application/json") && !m.equals("text/x-json") &&
            !m.equals("application/jsonrequest") && !m.endsWith("+json")) return empty(415);
        if (query != null && !query.isEmpty()) return empty(400);
        try {
            JsonNode root = JSON.readTree(input);
            JsonNode items = root == null ? null : root.get("items");
            if (items == null || !items.isArray() || items.size() != 100) return empty(400);
            long checksum = 0;
            for (JsonNode item : items) {
                JsonNode id = item.isObject() ? item.get("id") : null;
                if (id == null || !id.isNumber()) return empty(400);
                BigDecimal value = id.decimalValue();
                if (value.signum() < 0 || value.compareTo(BigDecimal.valueOf(1000000)) > 0) return empty(400);
                checksum += value.longValueExact();
            }
            return json(Map.of("count", 100, "checksum", checksum));
        } catch (Exception e) { return empty(400); }
    }
    public static Reply upload(String type, Parts parts) {
        if (!media(type).equals("multipart/form-data")) return empty(415);
        if (!BOUNDARY.matcher(type).find()) return empty(400);
        try {
            Upload selected = null;
            for (Upload part : parts.read()) {
                if (!"file".equals(part.name()) || "".equals(part.filename())) continue;
                if (part.filename() == null || selected != null) return empty(400);
                selected = part;
            }
            if (selected == null) return empty(400);
            MessageDigest hash = MessageDigest.getInstance("SHA-256");
            Integer first = null, last = null;
            try (InputStream input = selected.source().open()) {
                byte[] buffer = new byte[65536];
                int n;
                while ((n = input.read(buffer)) != -1) {
                    if (n == 0) continue;
                    if (first == null) first = buffer[0] & 255;
                    last = buffer[n - 1] & 255;
                    hash.update(buffer, 0, n);
                }
            }
            var result = new java.util.LinkedHashMap<String, Object>();
            result.put("first_byte", first);
            result.put("last_byte", last);
            result.put("checksum", HexFormat.of().formatHex(hash.digest()));
            return json(result);
        } catch (Exception e) { return empty(400); }
    }
}
