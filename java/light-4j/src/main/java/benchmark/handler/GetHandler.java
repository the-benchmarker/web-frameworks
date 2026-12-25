package benchmark.handler;

import com.networknt.handler.LightHttpHandler;
import io.undertow.server.HttpServerExchange;
import io.undertow.util.Headers;
import java.io.InputStream;

public class GetHandler implements LightHttpHandler {
    @Override public void handleRequest(HttpServerExchange exchange) throws Exception {
        if (exchange.isInIoThread()) {
            exchange.dispatch(() -> {
                try { handle(exchange); }
                catch (Exception e) { exchange.setStatusCode(400); exchange.endExchange(); }
            });
            return;
        }
        handle(exchange);
    }
    private void handle(HttpServerExchange ex) throws Exception {
        String path = ex.getRequestPath(), method = ex.getRequestMethod().toString();
        String type = ex.getRequestHeaders().getFirst(Headers.CONTENT_TYPE);
        Contract.Reply reply;
        if (method.equals("GET") && path.equals("/")) reply = Contract.empty(200);
        else if (method.equals("GET") && path.startsWith("/user/"))
            reply = Contract.user(ex.getPathParameters().get("id").getFirst());
        else if (method.equals("POST") && path.equals("/user")) reply = Contract.empty(200);
        else if (method.equals("GET") && path.equals("/serialization")) reply = Contract.serialize(ex.getQueryString());
        else if (method.equals("POST") && (path.equals("/deserialization") || path.equals("/upload"))) {
            ex.startBlocking();
            try (InputStream input = ex.getInputStream()) {
                reply = path.equals("/upload") ? Contract.rawUpload(type, input) : Contract.deserialize(type, ex.getQueryString(), input);
            }
        } else reply = Contract.empty(404);
        ex.setStatusCode(reply.status());
        if (reply.contentType() != null) ex.getResponseHeaders().put(Headers.CONTENT_TYPE, reply.contentType());
        if (reply.body().length == 0) ex.endExchange();
        else ex.getResponseSender().send(java.nio.ByteBuffer.wrap(reply.body()));
    }
}
