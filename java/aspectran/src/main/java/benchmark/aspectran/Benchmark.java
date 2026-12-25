package benchmark.aspectran;

import com.aspectran.core.activity.Translet;
import io.netty.handler.codec.http.FullHttpRequest;

public class Benchmark {
    private void reply(Translet translet, Contract.Reply result) throws Exception {
        var response = translet.getResponseAdapter();
        response.setStatus(result.status());
        if (result.contentType() != null) response.setContentType(result.contentType());
        response.getOutputStream().write(result.body());
    }
    private String query(Translet translet) {
        FullHttpRequest request = translet.getRequestAdaptee();
        String uri = request.uri();
        int q = uri.indexOf('?');
        return q < 0 ? "" : uri.substring(q + 1);
    }
    public void index(Translet t) throws Exception { reply(t, Contract.empty(200)); }
    public void user(Translet t) throws Exception { reply(t, Contract.user(t.getParameter("id"))); }
    public void create(Translet t) throws Exception { reply(t, Contract.empty(200)); }
    public void serialize(Translet t) throws Exception { reply(t, Contract.serialize(query(t))); }
    public void deserialize(Translet t) throws Exception {
        var req = t.getRequestAdapter();
        reply(t, Contract.deserialize(req.getHeader("Content-Type"), query(t), req.getInputStream()));
    }
    public void upload(Translet t) throws Exception {
        var req = t.getRequestAdapter();
        reply(t, Contract.rawUpload(req.getHeader("Content-Type"), req.getInputStream()));
    }
}
