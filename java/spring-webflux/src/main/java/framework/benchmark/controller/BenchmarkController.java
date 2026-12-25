package framework.benchmark.controller;

import framework.benchmark.Contract;
import java.io.ByteArrayInputStream;
import java.util.ArrayList;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.MediaType;
import org.springframework.http.codec.multipart.FilePart;
import org.springframework.http.codec.multipart.Part;
import org.springframework.stereotype.Component;
import org.springframework.web.reactive.function.server.*;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import static org.springframework.web.reactive.function.server.RouterFunctions.route;

@Component
public class BenchmarkController {
    private Mono<ServerResponse> reply(Contract.Reply r) {
        var response = ServerResponse.status(r.status());
        if (r.contentType() != null) response.contentType(MediaType.parseMediaType(r.contentType()));
        return r.body().length == 0 ? response.build() : response.bodyValue(r.body());
    }
    private Mono<ServerResponse> upload(ServerRequest request) {
        String type = request.headers().firstHeader("Content-Type");
        if (type == null || !type.split(";", 2)[0].trim().equalsIgnoreCase("multipart/form-data"))
            return reply(Contract.empty(415));
        return request.multipartData().flatMap(parts ->
            Flux.fromIterable(parts.values()).flatMapIterable(v -> v)
                .filter(p -> p.name().equals("file"))
                .concatMap(p -> readPart(p)).collectList()
                .flatMap(files -> reply(Contract.upload(type, () -> files))))
            .onErrorResume(e -> reply(Contract.empty(400)));
    }
    private Mono<Contract.Upload> readPart(Part part) {
        if (!(part instanceof FilePart file))
            return Mono.just(new Contract.Upload(part.name(), null, () -> new ByteArrayInputStream(new byte[0])));
        return DataBufferUtils.join(file.content()).map(buffer -> {
            byte[] data = new byte[buffer.readableByteCount()];
            buffer.read(data);
            DataBufferUtils.release(buffer);
            return new Contract.Upload(file.name(), file.filename(), () -> new ByteArrayInputStream(data));
        }).defaultIfEmpty(new Contract.Upload(file.name(), file.filename(), () -> new ByteArrayInputStream(new byte[0])));
    }
    @org.springframework.context.annotation.Bean
    public RouterFunction<ServerResponse> routes() {
        return route()
            .GET("/", r -> reply(Contract.empty(200)))
            .GET("/user/{id}", r -> reply(Contract.user(r.pathVariable("id"))))
            .POST("/user", r -> reply(Contract.empty(200)))
            .GET("/serialization", r -> reply(Contract.serialize(r.uri().getRawQuery())))
            .POST("/deserialization", r -> r.bodyToMono(byte[].class).defaultIfEmpty(new byte[0])
                .flatMap(data -> reply(Contract.deserialize(r.headers().firstHeader("Content-Type"),
                    r.uri().getRawQuery(), new ByteArrayInputStream(data)))))
            .POST("/upload", this::upload).build();
    }
}
