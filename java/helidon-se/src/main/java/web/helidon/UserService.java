package web.helidon;

import io.helidon.webserver.Routing;
import io.helidon.webserver.http.HttpRules;
import io.helidon.webserver.http.HttpService;
import io.helidon.webserver.http.ServerRequest;
import io.helidon.webserver.http.ServerResponse;

import java.util.regex.Pattern;

public class UserService implements HttpService {
    
    private static final Pattern ID_PATTERN = Pattern.compile("[0-9]{8}");

    @Override
    public void routing(HttpRules rules) {
        rules
                .post("/", this::postUserHandler)
                .get("/{id}", this::getUserHandler);
    }

    private void getUserHandler(ServerRequest request, ServerResponse response) {
        String id = request.path().pathParameters().get("id");
        if (id != null && ID_PATTERN.matcher(id).matches()) {
            response.header("Content-Type", "application/json").send("{\"id\":\"" + id + "\"}");
        } else {
            response.status(400).send();
        }
    }

    private void postUserHandler(ServerRequest request, ServerResponse response) {
        response.send("");
    }
}
