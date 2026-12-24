package org.apache.struts.benchmarker.example;

import org.apache.struts2.ServletActionContext;
import org.apache.struts2.action.Action;
import org.apache.struts2.action.UploadedFilesAware;
import org.apache.struts2.dispatcher.multipart.UploadedFile;
import java.util.ArrayList;
import java.util.List;
import java.io.File;
import java.io.ByteArrayInputStream;
import java.nio.file.Files;
import java.net.URLDecoder;
import java.nio.charset.StandardCharsets;

public class UserAction implements UploadedFilesAware {
    private List<UploadedFile> uploads = List.of();
    @Override public void withUploadedFiles(List<UploadedFile> files) { uploads = files; }
    private String reply(Contract.Reply result, String method) throws Exception {
        var request = ServletActionContext.getRequest();
        var response = ServletActionContext.getResponse();
        if (!request.getMethod().equals(method)) result = Contract.empty(405);
        response.setStatus(result.status());
        if (result.contentType() != null) response.setContentType(result.contentType());
        response.getOutputStream().write(result.body());
        return Action.NONE;
    }
    public String index() throws Exception { return reply(Contract.empty(200), "GET"); }
    public String create() throws Exception { return reply(Contract.empty(200), "POST"); }
    public String view() throws Exception {
        var req = ServletActionContext.getRequest();
        String path = req.getRequestURI().substring(req.getContextPath().length() + "/user/".length());
        String id;
        try { id = URLDecoder.decode(path.replace("+", "%2B"), StandardCharsets.UTF_8); }
        catch (IllegalArgumentException ex) { return reply(Contract.empty(400), "GET"); }
        return reply(Contract.user(id), "GET");
    }
    public String serialize() throws Exception {
        return reply(Contract.serialize(ServletActionContext.getRequest().getQueryString()), "GET");
    }
    public String deserialize() throws Exception {
        var req = ServletActionContext.getRequest();
        return reply(Contract.deserialize(req.getContentType(), req.getQueryString(), req.getInputStream()), "POST");
    }
    public String upload() throws Exception {
        var req = ServletActionContext.getRequest();
        return reply(Contract.upload(req.getContentType(), () -> {
            var files = new ArrayList<Contract.Upload>();
            for (var file : uploads) files.add(new Contract.Upload(file.getInputName(), file.getOriginalName(), () -> {
                Object content = file.getContent();
                if (content instanceof File f) return Files.newInputStream(f.toPath());
                if (content instanceof byte[] bytes) return new ByteArrayInputStream(bytes);
                throw new IllegalArgumentException("Unsupported uploaded file");
            }));
            if (req.getParameterValues("file") != null) files.add(new Contract.Upload("file", null, null));
            return files;
        }), "POST");
    }
}
