package benchmark;

import io.jooby.Jooby;
import io.jooby.MediaType;
import io.jooby.ServerOptions;
import io.jooby.netty.NettyServer;
import java.util.ArrayList;
import static io.jooby.ExecutionMode.EVENT_LOOP;

public class App extends Jooby {
    {
        get("/", ctx -> send(ctx, Contract.empty(200)));
        get("/user/{id}", ctx -> send(ctx, Contract.user(ctx.path("id").value())));
        post("/user", ctx -> send(ctx, Contract.empty(200)));
        get("/serialization", ctx -> send(ctx, Contract.serialize(ctx.queryString().replaceFirst("^\\?", ""))));
        post("/deserialization", ctx -> send(ctx, Contract.deserialize(ctx.header("Content-Type").value(""),
            ctx.queryString().replaceFirst("^\\?", ""), ctx.body().stream())));
        post("/upload", ctx -> send(ctx, Contract.upload(ctx.header("Content-Type").value(""), () -> {
            var files = new ArrayList<Contract.Upload>();
            for (var file : ctx.files())
                files.add(new Contract.Upload(file.getName(), file.getFileName(), file::stream));
            return files;
        })));
    }
    private static io.jooby.Context send(io.jooby.Context ctx, Contract.Reply r) {
        ctx.setResponseCode(r.status());
        if (r.contentType() != null) ctx.setResponseType(MediaType.json);
        return ctx.send(r.body());
    }
    public static void main(String[] args) {
        var options = new ServerOptions().setPort(3000).setDefaultHeaders(false);
        runApp(args, new NettyServer(options), EVENT_LOOP, App::new);
    }
}
