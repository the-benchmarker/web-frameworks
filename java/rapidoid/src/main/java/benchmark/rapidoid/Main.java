package benchmark.rapidoid;

import org.rapidoid.config.Conf;
import org.rapidoid.http.Req;
import org.rapidoid.http.Resp;
import org.rapidoid.setup.App;
import org.rapidoid.setup.On;
import java.io.ByteArrayInputStream;

public class Main {
    private static Resp reply(Resp response, Contract.Reply r) {
        response.code(r.status());
        if (r.contentType() != null) response.header("Content-Type", r.contentType());
        return response.body(r.body());
    }
    public static void main(String[] args) {
        App.run(args);
        Conf.HTTP.set("maxPipeline", 128);
        Conf.HTTP.set("timeout", 0);
        Conf.HTTP.sub("mandatoryHeaders").set("connection", false);
        On.port(3000);
        On.get("/").managed(false).serve((Req req, Resp res) -> reply(res, Contract.empty(200)));
        On.get("/user/{id}").managed(false).serve((Req req, Resp res) -> reply(res, Contract.user(req.param("id"))));
        On.post("/user").managed(false).serve((Req req, Resp res) -> reply(res, Contract.empty(200)));
        On.get("/serialization").managed(false).serve((Req req, Resp res) -> reply(res, Contract.serialize(req.query())));
        On.post("/deserialization").managed(false).serve((Req req, Resp res) -> reply(res, Contract.deserialize(
            req.header("Content-Type"), req.query(), new ByteArrayInputStream(req.body()))));
        On.post("/upload").managed(false).serve((Req req, Resp res) -> reply(res, Contract.rawUpload(
            req.header("Content-Type"), new ByteArrayInputStream(req.body()))));
    }
}
