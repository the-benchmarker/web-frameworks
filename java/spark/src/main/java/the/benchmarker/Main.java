package the.benchmarker;

import javax.servlet.MultipartConfigElement;
import java.util.ArrayList;
import static spark.Spark.*;

public class Main {
    private static String reply(spark.Response response, Contract.Reply r) {
        response.status(r.status());
        if (r.contentType() != null) response.type(r.contentType());
        return new String(r.body(), java.nio.charset.StandardCharsets.UTF_8);
    }
    public static void main(String[] args) {
        port(3000);
        get("/", (req, res) -> reply(res, Contract.empty(200)));
        get("/user/:id", (req, res) -> reply(res, Contract.user(req.params(":id"))));
        post("/user", (req, res) -> reply(res, Contract.empty(200)));
        get("/serialization", (req, res) -> reply(res, Contract.serialize(req.queryString())));
        post("/deserialization", (req, res) -> reply(res, Contract.deserialize(
            req.contentType(), req.queryString(), req.raw().getInputStream())));
        post("/upload", (req, res) -> reply(res, Contract.upload(req.contentType(), () -> {
            req.attribute("org.eclipse.jetty.multipartConfig", new MultipartConfigElement(
                System.getProperty("java.io.tmpdir"), 32 * 1024 * 1024, 33 * 1024 * 1024, 65536));
            var parts = new ArrayList<Contract.Upload>();
            for (var part : req.raw().getParts())
                parts.add(new Contract.Upload(part.getName(), part.getSubmittedFileName(), part::getInputStream));
            return parts;
        })));
    }
}
