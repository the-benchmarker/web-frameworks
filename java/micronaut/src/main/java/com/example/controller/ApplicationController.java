package server.controller;

import io.micronaut.core.annotation.NonBlocking;
import io.micronaut.core.annotation.Nullable;
import io.micronaut.http.*;
import io.micronaut.http.annotation.*;
import java.io.ByteArrayInputStream;

@Controller @NonBlocking
public class ApplicationController {
    private HttpResponse<byte[]> reply(Contract.Reply r) {
        MutableHttpResponse<byte[]> response = HttpResponse.<byte[]>status(r.status());
        if (r.contentType() != null) response.contentType(r.contentType());
        return response.body(r.body());
    }
    @Get("/") public HttpResponse<byte[]> index() { return reply(Contract.empty(200)); }
    @Get("/user/{id}") public HttpResponse<byte[]> user(String id) { return reply(Contract.user(id)); }
    @Post("/user") public HttpResponse<byte[]> create() { return reply(Contract.empty(200)); }
    @Get("/serialization") public HttpResponse<byte[]> serialize(HttpRequest<?> req) {
        return reply(Contract.serialize(req.getUri().getRawQuery()));
    }
    @Post(value="/deserialization", consumes=MediaType.ALL)
    public HttpResponse<byte[]> deserialize(HttpRequest<?> req, @Body @Nullable byte[] body) {
        return reply(Contract.deserialize(req.getContentType().map(Object::toString).orElse(""), req.getUri().getRawQuery(),
            new ByteArrayInputStream(body == null ? new byte[0] : body)));
    }
    @Post(value="/upload", consumes=MediaType.ALL)
    public HttpResponse<byte[]> upload(HttpRequest<?> req, @Body @Nullable byte[] body) {
        return reply(Contract.rawUpload(req.getContentType().map(Object::toString).orElse(""),
            new ByteArrayInputStream(body == null ? new byte[0] : body)));
    }
}
