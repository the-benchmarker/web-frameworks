package web.helidon;

import io.helidon.webserver.Routing;
import io.helidon.webserver.http.HttpRules;
import io.helidon.webserver.http.HttpService;
import io.helidon.webserver.http.ServerRequest;
import io.helidon.webserver.http.ServerResponse;

import java.security.MessageDigest;
import java.util.regex.Pattern;

public class UploadService implements HttpService {
    
    private static final Pattern BOUNDARY_PATTERN = Pattern.compile(
        "(?:^|;)\\s*boundary=(?:\"([0-9A-Za-z'()+_,./:=? -]{1,70})\"|([0-9A-Za-z'()+_,./:=?-]{1,70}))\\s*(?=;|$)",
        Pattern.CASE_INSENSITIVE);

    @Override
    public void routing(HttpRules rules) {
        rules.post("/", this::postUploadHandler);
    }

    private void postUploadHandler(ServerRequest request, ServerResponse response) {
        String contentType = request.headers().first(io.helidon.http.HeaderNames.CONTENT_TYPE).orElse("");
        
        String mediaType = media(contentType);
        if (!mediaType.equals("multipart/form-data")) {
            response.status(415).send();
            return;
        }
        
        if (!BOUNDARY_PATTERN.matcher(contentType).find()) {
            response.status(400).send();
            return;
        }
        
        // Helidon SE doesn't have built-in multipart support in the simple API
        // For now, return 501 Not Implemented
        // TODO: Implement multipart parsing for Helidon SE
        response.status(501).send();
    }

    private static String media(String type) {
        return type == null ? "" : type.split(";", 2)[0].trim().toLowerCase(java.util.Locale.ROOT);
    }
}
