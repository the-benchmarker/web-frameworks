package web.helidon;

import io.helidon.config.Config;
import io.helidon.http.HeaderNames;
import io.helidon.webserver.WebServer;
import io.helidon.webserver.http.HttpRules;
import io.helidon.webserver.http.ServerRequest;
import io.helidon.webserver.http.ServerResponse;

public class Main {
    private static void reply(ServerResponse response, Contract.Reply r) {
        response.status(r.status());
        if (r.contentType() != null) response.header("Content-Type", r.contentType());
        response.send(r.body());
    }
    private static String type(ServerRequest req) { return req.headers().first(HeaderNames.CONTENT_TYPE).orElse(""); }
    private static void routes(HttpRules rules) {
        rules.get("/", (req, res) -> reply(res, Contract.empty(200)))
            .get("/user/{id}", (req, res) -> reply(res, Contract.user(req.path().pathParameters().get("id"))))
            .post("/user", (req, res) -> reply(res, Contract.empty(200)))
            .get("/serialization", (req, res) -> reply(res, Contract.serialize(req.query().rawValue())))
            .post("/deserialization", (req, res) -> reply(res, Contract.deserialize(type(req), req.query().rawValue(), req.content().inputStream())))
            .post("/upload", (req, res) -> reply(res, Contract.rawUpload(type(req), req.content().inputStream())));
    }
    public static void main(String[] args) {
        WebServer.builder().port(3000).routing(Main::routes).build().start();
    }
}
