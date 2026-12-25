package the.benchmarker;

import io.undertow.Undertow;
import io.undertow.server.HttpServerExchange;
import io.undertow.server.RoutingHandler;
import io.undertow.server.handlers.form.FormData;
import io.undertow.server.handlers.form.FormParserFactory;
import io.undertow.util.Headers;
import io.undertow.util.PathTemplateMatch;
import java.nio.ByteBuffer;
import java.util.ArrayList;

public class Main {
    private static void reply(HttpServerExchange exchange, Contract.Reply r) {
        exchange.setStatusCode(r.status());
        if (r.contentType() != null) exchange.getResponseHeaders().put(Headers.CONTENT_TYPE, r.contentType());
        exchange.getResponseSender().send(ByteBuffer.wrap(r.body()));
    }
    public static void main(String[] args) {
        var routes = new RoutingHandler()
            .get("/", e -> reply(e, Contract.empty(200)))
            .get("/user/{id}", e -> reply(e, Contract.user(e.getAttachment(PathTemplateMatch.ATTACHMENT_KEY).getParameters().get("id"))))
            .post("/user", e -> reply(e, Contract.empty(200)))
            .get("/serialization", e -> reply(e, Contract.serialize(e.getQueryString())))
            ;
        // The body and multipart parsers perform blocking reads on a worker thread.
        routes.post("/deserialization", e -> {
            if (e.isInIoThread()) { e.dispatch(() -> deserialize(e)); return; }
            deserialize(e);
        });
        routes.post("/upload", e -> {
            if (e.isInIoThread()) { e.dispatch(() -> upload(e)); return; }
            upload(e);
        });
        Undertow.builder().addHttpListener(3000, "0.0.0.0").setHandler(routes).build().start();
    }
    private static void deserialize(HttpServerExchange e) {
        try {
            e.startBlocking();
            reply(e, Contract.deserialize(e.getRequestHeaders().getFirst(Headers.CONTENT_TYPE), e.getQueryString(), e.getInputStream()));
        } catch (Exception ex) { reply(e, Contract.empty(400)); }
    }
    private static void upload(HttpServerExchange e) {
        String type = e.getRequestHeaders().getFirst(Headers.CONTENT_TYPE);
        if (type == null || !type.split(";", 2)[0].trim().equalsIgnoreCase("multipart/form-data")) {
            reply(e, Contract.empty(415)); return;
        }
        try {
            e.startBlocking();
            var parser = FormParserFactory.builder().build().createParser(e);
            if (parser == null) { reply(e, Contract.empty(400)); return; }
            try (parser) {
                reply(e, Contract.upload(type, () -> {
                    FormData form = parser.parseBlocking();
                    var parts = new ArrayList<Contract.Upload>();
                    for (var name : form) for (var value : form.get(name))
                        parts.add(new Contract.Upload(name, value.isFileItem() ? value.getFileName() : null,
                            () -> value.getFileItem().getInputStream()));
                    return parts;
                }));
            }
        } catch (Exception ex) { if (!e.isResponseStarted()) reply(e, Contract.empty(400)); }
    }
}
