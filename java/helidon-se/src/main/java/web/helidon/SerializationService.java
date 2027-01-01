package web.helidon;

import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.ObjectMapper;
import io.helidon.webserver.Routing;
import io.helidon.webserver.http.HttpRules;
import io.helidon.webserver.http.HttpService;
import io.helidon.webserver.http.ServerRequest;
import io.helidon.webserver.http.ServerResponse;

import java.net.URLDecoder;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;

public class SerializationService implements HttpService {
    
    private static final ObjectMapper JSON = new ObjectMapper()
        .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS)
        .enable(DeserializationFeature.USE_BIG_DECIMAL_FOR_FLOATS);
    
    private static final Pattern SEED_PATTERN = Pattern.compile("[a-z]{8}");

    @Override
    public void routing(HttpRules rules) {
        rules.get("/", this::getSerializationHandler);
    }

    private void getSerializationHandler(ServerRequest request, ServerResponse response) {
        String query = request.query().toString();
        try {
            if (query == null || query.contains("&")) {
                response.status(400).send();
                return;
            }
            String[] pair = query.split("=", 2);
            if (pair.length != 2 || !URLDecoder.decode(pair[0], StandardCharsets.UTF_8).equals("seed")) {
                response.status(400).send();
                return;
            }
            String seed = URLDecoder.decode(pair[1], StandardCharsets.UTF_8);
            if (!SEED_PATTERN.matcher(seed).matches()) {
                response.status(400).send();
                return;
            }
            List<Map<String, String>> result = new ArrayList<>(100);
            for (int i = 0; i < 100; i++) {
                result.add(Map.of("seed", seed));
            }
            response.header("Content-Type", "application/json").send(JSON.writeValueAsBytes(result));
        } catch (IllegalArgumentException e) {
            response.status(400).send();
        } catch (Exception e) {
            response.status(400).send();
        }
    }
}
