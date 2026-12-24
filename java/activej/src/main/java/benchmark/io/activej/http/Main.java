package benchmark.io.activej.http;

import io.activej.config.Config;
import io.activej.http.AsyncServlet;
import io.activej.http.HttpResponse;
import io.activej.http.RoutingServlet;
import io.activej.inject.annotation.Provides;
import io.activej.inject.module.AbstractModule;
import io.activej.inject.module.Module;
import io.activej.launchers.http.MultithreadedHttpServerLauncher;
import io.activej.promise.Promise;
import io.activej.worker.annotation.Worker;
import java.net.InetSocketAddress;
import java.io.ByteArrayInputStream;
import static io.activej.config.Config.ofSystemProperties;
import static io.activej.config.converter.ConfigConverters.ofInetSocketAddress;
import static io.activej.http.HttpMethod.GET;
import static io.activej.http.HttpMethod.POST;

public final class Main extends MultithreadedHttpServerLauncher {
    private static HttpResponse reply(Contract.Reply r) {
        var response = HttpResponse.ofCode(r.status()).withBody(r.body());
        if (r.contentType() != null) response.withHeader(io.activej.http.HttpHeaders.CONTENT_TYPE, r.contentType());
        return response.build();
    }
    @Provides @Worker
    AsyncServlet mainServlet() {
        return RoutingServlet.create()
            .map(GET, "/", req -> Promise.of(reply(Contract.empty(200))))
            .map(GET, "/user/:id", req -> Promise.of(reply(Contract.user(req.getPathParameter("id")))))
            .map(POST, "/user", req -> Promise.of(reply(Contract.empty(200))))
            .map(GET, "/serialization", req -> Promise.of(reply(Contract.serialize(req.getQuery()))))
            .map(POST, "/deserialization", req -> req.loadBody().map(buf -> {
                try { return reply(Contract.deserialize(req.getHeader(io.activej.http.HttpHeaders.CONTENT_TYPE),
                    req.getQuery(), new ByteArrayInputStream(buf.asArray()))); }
                finally { buf.recycle(); }
            }))
            .map(POST, "/upload", req -> req.loadBody().map(buf -> {
                try { return reply(Contract.rawUpload(req.getHeader(io.activej.http.HttpHeaders.CONTENT_TYPE),
                    new ByteArrayInputStream(buf.asArray()))); }
                finally { buf.recycle(); }
            }));
    }
    @Override protected Module getOverrideModule() {
        return new AbstractModule() {
            @Provides Config config() {
                return Config.create().with("http.listenAddresses", Config.ofValue(ofInetSocketAddress(), new InetSocketAddress(3000)))
                    .with("workers", "" + Runtime.getRuntime().availableProcessors()).overrideWith(ofSystemProperties("config"));
            }
        };
    }
    public static void main(String[] args) throws Exception { new Main().launch(args); }
}
