package yolo;

import jakarta.ws.rs.*;
import jakarta.ws.rs.core.Context;
import jakarta.ws.rs.core.MediaType;
import jakarta.ws.rs.core.Response;
import jakarta.ws.rs.core.UriInfo;
import java.io.InputStream;
import org.jboss.resteasy.reactive.RestForm;
import org.jboss.resteasy.reactive.multipart.FileUpload;
import java.util.ArrayList;
import java.nio.file.Files;
import java.util.List;

@Path("/")
public class BenchmarkResource {
    private Response reply(Contract.Reply r) {
        var result = Response.status(r.status());
        if (r.contentType() != null) result.type(r.contentType());
        if (r.body().length != 0) result.entity(r.body());
        return result.build();
    }
    @GET public Response root() { return reply(Contract.empty(200)); }
    @GET @Path("/user/{id}") public Response user(@PathParam("id") String id) { return reply(Contract.user(id)); }
    @POST @Path("/user") public Response create() { return reply(Contract.empty(200)); }
    @GET @Path("/serialization") public Response serialize(@Context UriInfo uri) {
        return reply(Contract.serialize(uri.getRequestUri().getRawQuery()));
    }
    @POST @Path("/deserialization") public Response deserialize(@HeaderParam("Content-Type") String type,
            @Context UriInfo uri, InputStream body) {
        return reply(Contract.deserialize(type, uri.getRequestUri().getRawQuery(), body));
    }
    @POST @Path("/upload") @Consumes(MediaType.MULTIPART_FORM_DATA)
    public Response upload(@HeaderParam("Content-Type") String type, @RestForm(FileUpload.ALL) List<FileUpload> files) {
        return reply(Contract.upload(type, () -> {
            var parts = new ArrayList<Contract.Upload>();
            for (var f : files) parts.add(new Contract.Upload(f.name(), f.fileName(), () -> Files.newInputStream(f.uploadedFile())));
            return parts;
        }));
    }
}
