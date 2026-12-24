package web.helidon;

import jakarta.ws.rs.*;
import jakarta.enterprise.context.ApplicationScoped;
import jakarta.ws.rs.core.*;
import java.io.InputStream;
import java.util.List;

@ApplicationScoped
@Path("/")
public class UserResource {
    private Response reply(Contract.Reply r) {
        var builder = Response.status(r.status());
        if (r.contentType() != null) builder.type(r.contentType());
        if (r.body().length != 0) builder.entity(r.body());
        return builder.build();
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
    public Response upload(@HeaderParam("Content-Type") String type, List<EntityPart> parts) {
        return reply(Contract.upload(type, () -> parts.stream().map(part ->
            new Contract.Upload(part.getName(), part.getFileName().orElse(null), part::getContent)).toList()));
    }
}
