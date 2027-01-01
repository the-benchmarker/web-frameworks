package web.helidon;

import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import io.helidon.webserver.Routing;
import io.helidon.webserver.http.HttpRules;
import io.helidon.webserver.http.HttpService;
import io.helidon.webserver.http.ServerRequest;
import io.helidon.webserver.http.ServerResponse;

import java.io.InputStream;
import java.math.BigDecimal;
import java.util.Map;

public class DeserializationService implements HttpService {
    
    private static final ObjectMapper JSON = new ObjectMapper()
        .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS)
        .enable(DeserializationFeature.USE_BIG_DECIMAL_FOR_FLOATS);

    @Override
    public void routing(HttpRules rules) {
        rules.post("/", this::postDeserializationHandler);
    }

    private void postDeserializationHandler(ServerRequest request, ServerResponse response) {
        String contentType = request.headers().first(io.helidon.http.HeaderNames.CONTENT_TYPE).orElse("");
        String query = request.query().toString();
        
        if (query != null && !query.isEmpty()) {
            response.status(400).send();
            return;
        }
        
        String mediaType = media(contentType);
        if (!mediaType.equals("application/json") && 
            !mediaType.equals("text/x-json") &&
            !mediaType.equals("application/jsonrequest") &&
            !mediaType.endsWith("+json")) {
            response.status(415).send();
            return;
        }
        
        try {
            InputStream input = request.content().inputStream();
            JsonNode root = JSON.readTree(input);
            JsonNode items = root == null ? null : root.get("items");
            if (items == null || !items.isArray() || items.size() != 100) {
                response.status(400).send();
                return;
            }
            long checksum = 0;
            for (JsonNode item : items) {
                JsonNode id = item.isObject() ? item.get("id") : null;
                if (id == null || !id.isNumber()) {
                    response.status(400).send();
                    return;
                }
                BigDecimal value = id.decimalValue();
                if (value.signum() < 0 || value.compareTo(BigDecimal.valueOf(1000000)) > 0) {
                    response.status(400).send();
                    return;
                }
                checksum += value.longValueExact();
            }
            response.header("Content-Type", "application/json")
                .send(JSON.writeValueAsBytes(Map.of("count", 100, "checksum", checksum)));
        } catch (Exception e) {
            response.status(400).send();
        }
    }

    private static String media(String type) {
        return type == null ? "" : type.split(";", 2)[0].trim().toLowerCase(java.util.Locale.ROOT);
    }
}
