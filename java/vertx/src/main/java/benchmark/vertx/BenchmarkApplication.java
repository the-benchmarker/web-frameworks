package benchmark.vertx;

import io.vertx.core.AbstractVerticle;
import io.vertx.core.Promise;
import io.vertx.core.buffer.Buffer;
import io.vertx.core.http.HttpMethod;
import io.vertx.core.http.HttpServerRequest;
import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.util.ArrayList;

public class BenchmarkApplication extends AbstractVerticle {
    @Override public void start(Promise<Void> ready) {
        vertx.createHttpServer().requestHandler(this::handle).listen(3000)
            .onFailure(ready::fail).onSuccess(server -> ready.complete());
    }
    private void reply(HttpServerRequest req, Contract.Reply r) {
        var res = req.response().setStatusCode(r.status());
        if (r.contentType() != null) res.putHeader("Content-Type", r.contentType());
        res.end(Buffer.buffer(r.body()));
    }
    private void handle(HttpServerRequest req) {
        String path = req.path();
        String type = req.getHeader("Content-Type");
        if (req.method() == HttpMethod.GET && path.equals("/")) reply(req, Contract.empty(200));
        else if (req.method() == HttpMethod.GET && path.startsWith("/user/") && !path.substring(6).contains("/")) {
            String id;
            try { id = java.net.URLDecoder.decode(path.substring(6), java.nio.charset.StandardCharsets.UTF_8); }
            catch (IllegalArgumentException ex) { reply(req, Contract.empty(400)); return; }
            reply(req, Contract.user(id));
        } else if (req.method() == HttpMethod.POST && path.equals("/user")) reply(req, Contract.empty(200));
        else if (req.method() == HttpMethod.GET && path.equals("/serialization")) reply(req, Contract.serialize(req.query()));
        else if (req.method() == HttpMethod.POST && path.equals("/deserialization")) {
            req.body().onSuccess(body -> reply(req, Contract.deserialize(type, req.query(),
                new ByteArrayInputStream(body.getBytes())))).onFailure(e -> reply(req, Contract.empty(400)));
        } else if (req.method() == HttpMethod.POST && path.equals("/upload")) {
            if (type == null || !type.split(";", 2)[0].trim().equalsIgnoreCase("multipart/form-data")) {
                reply(req, Contract.empty(415)); return;
            }
            var parts = new ArrayList<Contract.Upload>();
            req.setExpectMultipart(true);
            req.uploadHandler(file -> {
                var bytes = new ByteArrayOutputStream();
                parts.add(new Contract.Upload(file.name(), file.filename(), () -> new ByteArrayInputStream(bytes.toByteArray())));
                file.handler(chunk -> bytes.writeBytes(chunk.getBytes()));
            });
            req.exceptionHandler(e -> { if (!req.response().ended()) reply(req, Contract.empty(400)); });
            req.endHandler(v -> {
                if (req.formAttributes().contains("file"))
                    parts.add(new Contract.Upload("file", null, () -> new ByteArrayInputStream(new byte[0])));
                reply(req, Contract.upload(type, () -> parts));
            });
        } else reply(req, Contract.empty(404));
    }
}
