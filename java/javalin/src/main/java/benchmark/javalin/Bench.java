package benchmark.javalin;

import io.javalin.Javalin;
import io.javalin.http.Context;
import java.util.ArrayList;

public class Bench {
    private static void reply(Context ctx, Contract.Reply r) {
        ctx.status(r.status());
        if (r.contentType() != null) ctx.contentType(r.contentType());
        ctx.result(r.body());
    }
    public static void main(String[] args) {
        var app = Javalin.create(config -> {
            config.startup.showJavalinBanner = false;
            config.routes.get("/", ctx -> reply(ctx, Contract.empty(200)));
            config.routes.get("/user/{id}", ctx -> reply(ctx, Contract.user(ctx.pathParam("id"))));
            config.routes.post("/user", ctx -> reply(ctx, Contract.empty(200)));
            config.routes.get("/serialization", ctx -> reply(ctx, Contract.serialize(ctx.req().getQueryString())));
            config.routes.post("/deserialization", ctx -> reply(ctx, Contract.deserialize(
                ctx.req().getContentType(), ctx.req().getQueryString(), ctx.bodyInputStream())));
            config.routes.post("/upload", ctx -> reply(ctx, Contract.upload(ctx.req().getContentType(), () -> {
                var parts = new ArrayList<Contract.Upload>();
                for (var part : ctx.req().getParts())
                    parts.add(new Contract.Upload(part.getName(), part.getSubmittedFileName(), part::getInputStream));
                return parts;
            })));
        }).start(3000);
    }
}
