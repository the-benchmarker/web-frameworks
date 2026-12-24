package com.example;

import com.fasterxml.jackson.databind.ObjectMapper;
import com.hellokaton.blade.Blade;
import com.hellokaton.blade.mvc.RouteContext;
import java.io.ByteArrayInputStream;
import java.lang.reflect.Method;
import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;

public class Application {
    private static final ObjectMapper JSON = new ObjectMapper();

    private static Object requestValue(RouteContext ctx, String... names) {
        Object request = ctx.request();
        for (String name : names) {
            try {
                Method method = request.getClass().getMethod(name);
                Object value = method.invoke(request);
                if (value != null) return value;
            } catch (ReflectiveOperationException ignored) {
                // Blade request implementations expose different accessors.
            }
        }
        return null;
    }

    private static String query(RouteContext ctx) {
        Object value = requestValue(ctx, "queryString", "getQueryString");
        if (value != null) return value.toString();
        value = requestValue(ctx, "uri", "getUri", "url");
        if (value == null) return null;
        String uri = value.toString();
        int mark = uri.indexOf('?');
        return mark < 0 ? "" : uri.substring(mark + 1);
    }

    private static byte[] body(RouteContext ctx, boolean binary) {
        Object value = requestValue(ctx, "body", "bodyToBytes", "bodyBytes", "getBody");
        if (value instanceof byte[]) return (byte[]) value;
        if (value instanceof ByteBuffer) {
            ByteBuffer buffer = ((ByteBuffer) value).duplicate();
            byte[] bytes = new byte[buffer.remaining()];
            buffer.get(bytes);
            return bytes;
        }
        if (value != null) {
            try {
                int length = (Integer) value.getClass().getMethod("readableBytes").invoke(value);
                int index = (Integer) value.getClass().getMethod("readerIndex").invoke(value);
                byte[] bytes = new byte[length];
                value.getClass().getMethod("getBytes", int.class, byte[].class).invoke(value, index, bytes);
                return bytes;
            } catch (ReflectiveOperationException | ClassCastException ignored) {}
        }
        if (binary) throw new IllegalStateException("Raw request body unavailable");
        return ctx.bodyToString().getBytes(StandardCharsets.UTF_8);
    }

    private static void reply(RouteContext ctx, Contract.Reply reply) {
        ctx.status(reply.status());
        if (reply.contentType() == null) {
            ctx.text("");
        } else {
            try { ctx.json(JSON.readValue(reply.body(), Object.class)); }
            catch (Exception e) { ctx.status(500).text(""); }
        }
    }

    public static void main(String[] args) {
        Blade.of()
            .get("/", ctx -> reply(ctx, Contract.empty(200)))
            .get("/user/:id", ctx -> reply(ctx, Contract.user(ctx.path("id"))))
            .post("/user", ctx -> reply(ctx, Contract.empty(200)))
            .get("/serialization", ctx -> {
                String query = query(ctx);
                reply(ctx, query == null ? Contract.empty(400) : Contract.serialize(query));
            })
            .post("/deserialization", ctx -> {
                String query = query(ctx);
                if (query == null) { reply(ctx, Contract.empty(400)); return; }
                reply(ctx, Contract.deserialize(ctx.header("Content-Type"), query,
                    new ByteArrayInputStream(body(ctx, false))));
            })
            .post("/upload", ctx -> {
                String type = ctx.header("Content-Type");
                try { reply(ctx, Contract.rawUpload(type, new ByteArrayInputStream(body(ctx, true)))); }
                catch (RuntimeException e) { reply(ctx, Contract.empty(400)); }
            })
            .start(Application.class, args);
    }
}
