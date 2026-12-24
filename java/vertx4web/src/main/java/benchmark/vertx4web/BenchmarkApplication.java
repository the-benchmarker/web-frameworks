package benchmark.vertx4web;

import io.vertx.core.AbstractVerticle;
import io.vertx.core.Promise;
import io.vertx.core.buffer.Buffer;
import io.vertx.ext.web.Router;
import io.vertx.ext.web.RoutingContext;
import io.vertx.ext.web.handler.BodyHandler;
import java.io.ByteArrayInputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;

public class BenchmarkApplication extends AbstractVerticle {
    private void reply(RoutingContext ctx, Contract.Reply r) {
        var response = ctx.response().setStatusCode(r.status());
        if (r.contentType() != null) response.putHeader("Content-Type", r.contentType());
        response.end(Buffer.buffer(r.body()));
    }
    @Override public void start(Promise<Void> ready) {
        Router router = Router.router(vertx);
        router.get("/").handler(ctx -> reply(ctx, Contract.empty(200)));
        router.get("/user/:id").handler(ctx -> reply(ctx, Contract.user(ctx.pathParam("id"))));
        router.post("/user").handler(ctx -> reply(ctx, Contract.empty(200)));
        router.get("/serialization").handler(ctx -> reply(ctx, Contract.serialize(ctx.request().query())));
        router.post("/deserialization").handler(BodyHandler.create()).handler(ctx ->
            reply(ctx, Contract.deserialize(ctx.request().getHeader("Content-Type"), ctx.request().query(),
                new ByteArrayInputStream(ctx.body().buffer().getBytes()))));
        router.post("/upload").handler(ctx -> {
            String type = ctx.request().getHeader("Content-Type");
            if (type == null || !type.split(";", 2)[0].trim().equalsIgnoreCase("multipart/form-data"))
                reply(ctx, Contract.empty(415));
            else ctx.next();
        }).handler(BodyHandler.create().setDeleteUploadedFilesOnEnd(true)).handler(ctx ->
            reply(ctx, Contract.upload(ctx.request().getHeader("Content-Type"), () -> {
                var files = new ArrayList<Contract.Upload>();
                for (var f : ctx.fileUploads())
                    files.add(new Contract.Upload(f.name(), f.fileName(), () -> Files.newInputStream(Path.of(f.uploadedFileName()))));
                if (ctx.request().formAttributes().contains("file"))
                    files.add(new Contract.Upload("file", null, () -> new ByteArrayInputStream(new byte[0])));
                return files;
            }))).failureHandler(ctx -> reply(ctx, Contract.empty(400)));
        vertx.createHttpServer().requestHandler(router).listen(3000)
            .onFailure(ready::fail).onSuccess(server -> ready.complete());
    }
}
