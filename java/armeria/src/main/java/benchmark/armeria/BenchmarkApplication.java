package benchmark.armeria;

import com.linecorp.armeria.common.*;
import com.linecorp.armeria.server.Server;
import com.linecorp.armeria.server.ServiceRequestContext;
import com.linecorp.armeria.server.annotation.*;
import java.io.ByteArrayInputStream;
import java.util.concurrent.CompletionStage;

public class BenchmarkApplication {
    private static HttpResponse reply(Contract.Reply r) {
        var headers = ResponseHeaders.builder(HttpStatus.valueOf(r.status()));
        if (r.contentType() != null) headers.set(HttpHeaderNames.CONTENT_TYPE, r.contentType());
        return HttpResponse.of(headers.build(), HttpData.wrap(r.body()));
    }
    private static String query(ServiceRequestContext ctx) {
        String path = ctx.request().headers().path();
        int q = path.indexOf('?');
        return q < 0 ? "" : path.substring(q + 1);
    }
    public static final class UserService {
        @Get("/") public HttpResponse index() { return reply(Contract.empty(200)); }
        @Get("/user/:id") public HttpResponse user(@Param("id") String id) { return reply(Contract.user(id)); }
        @Post("/user") public HttpResponse create() { return reply(Contract.empty(200)); }
        @Get("/serialization") public HttpResponse serialize(ServiceRequestContext ctx) { return reply(Contract.serialize(query(ctx))); }
        @Post("/deserialization") public CompletionStage<HttpResponse> deserialize(ServiceRequestContext ctx, HttpRequest req) {
            return req.aggregate().thenApply(data -> reply(Contract.deserialize(req.headers().get(HttpHeaderNames.CONTENT_TYPE),
                query(ctx), new ByteArrayInputStream(data.content().array()))));
        }
        @Post("/upload") public CompletionStage<HttpResponse> upload(HttpRequest req) {
            return req.aggregate().thenApply(data -> reply(Contract.rawUpload(req.headers().get(HttpHeaderNames.CONTENT_TYPE),
                new ByteArrayInputStream(data.content().array()))));
        }
    }
    public static void main(String... args) {
        Server server = Server.builder().http(3000).annotatedService(new UserService()).build();
        server.closeOnJvmShutdown();
        server.start().join();
    }
}
