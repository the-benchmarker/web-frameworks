package the.benchmarker;

import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import jakarta.ws.rs.*;
import jakarta.ws.rs.core.MediaType;
import jakarta.ws.rs.core.Response;
import java.io.InputStream;
import java.math.BigDecimal;
import java.net.URLDecoder;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;
import org.glassfish.jersey.media.multipart.FormDataContentDisposition;
import org.glassfish.jersey.media.multipart.FormDataParam;

@Path("/")
public class MyResource {
    
    private static final ObjectMapper JSON = new ObjectMapper()
        .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS)
        .enable(DeserializationFeature.USE_BIG_DECIMAL_FOR_FLOATS);
    
    private static final Pattern ID_PATTERN = Pattern.compile("[0-9]{8}");
    private static final Pattern SEED_PATTERN = Pattern.compile("[a-z]{8}");
    private static final Pattern BOUNDARY_PATTERN = Pattern.compile(
        "(?:^|;)\\s*boundary=(?:\"([0-9A-Za-z'()+_,./:=? -]{1,70})\"|([0-9A-Za-z'()+_,./:=?-]{1,70}))\\s*(?=;|$)",
        Pattern.CASE_INSENSITIVE);

    @GET
    @Produces(MediaType.TEXT_PLAIN)
    public String getIt() {
        return "";
    }

    @GET
    @Path("/user/{id}")
    @Produces(MediaType.APPLICATION_JSON)
    public Response getUser(@PathParam("id") String id) {
        if (id != null && ID_PATTERN.matcher(id).matches()) {
            String json = "{\"id\":\"" + id + "\"}";
            return Response.ok(json, MediaType.APPLICATION_JSON).build();
        }
        return Response.status(400).build();
    }

    @POST
    @Path("/user")
    @Produces(MediaType.TEXT_PLAIN)
    public String postUser() {
        return "";
    }

    @GET
    @Path("/serialization")
    @Produces(MediaType.APPLICATION_JSON)
    public Response serialization(@QueryParam("seed") String seed) {
        if (seed == null || !SEED_PATTERN.matcher(seed).matches()) {
            return Response.status(400).build();
        }
        List<Map<String, String>> result = new ArrayList<>(100);
        for (int i = 0; i < 100; i++) {
            result.add(Map.of("seed", seed));
        }
        try {
            String json = JSON.writeValueAsString(result);
            return Response.ok(json, MediaType.APPLICATION_JSON).build();
        } catch (Exception e) {
            return Response.status(400).build();
        }
    }

    @POST
    @Path("/deserialization")
    @Consumes({MediaType.APPLICATION_JSON, "text/x-json", "application/jsonrequest", "application/*+json"})
    @Produces(MediaType.APPLICATION_JSON)
    public Response deserialization(InputStream input) {
        try {
            JsonNode root = JSON.readTree(input);
            JsonNode items = root == null ? null : root.get("items");
            if (items == null || !items.isArray() || items.size() != 100) {
                return Response.status(400).build();
            }
            long checksum = 0;
            for (JsonNode item : items) {
                JsonNode id = item.isObject() ? item.get("id") : null;
                if (id == null || !id.isNumber()) {
                    return Response.status(400).build();
                }
                BigDecimal value = id.decimalValue();
                if (value.signum() < 0 || value.compareTo(BigDecimal.valueOf(1000000)) > 0) {
                    return Response.status(400).build();
                }
                checksum += value.longValueExact();
            }
            String json = JSON.writeValueAsString(Map.of("count", 100, "checksum", checksum));
            return Response.ok(json, MediaType.APPLICATION_JSON).build();
        } catch (Exception e) {
            return Response.status(400).build();
        }
    }

    @POST
    @Path("/upload")
    @Consumes(MediaType.MULTIPART_FORM_DATA)
    @Produces(MediaType.APPLICATION_JSON)
    public Response upload(@FormDataParam("file") InputStream file,
                          @FormDataParam("file") FormDataContentDisposition fileDisposition) {
        // Jersey multipart requires jackson or other provider
        // For now, return 501 if file handling fails
        if (file == null || fileDisposition == null || fileDisposition.getFileName() == null || fileDisposition.getFileName().isEmpty()) {
            return Response.status(400).build();
        }
        
        try {
            MessageDigest hash = MessageDigest.getInstance("SHA-256");
            Integer first = null, last = null;
            byte[] buffer = new byte[65536];
            int n;
            while ((n = file.read(buffer)) != -1) {
                if (n == 0) continue;
                if (first == null) first = buffer[0] & 255;
                last = buffer[n - 1] & 255;
                hash.update(buffer, 0, n);
            }
            
            var result = new java.util.LinkedHashMap<String, Object>();
            result.put("first_byte", first);
            result.put("last_byte", last);
            result.put("checksum", HexFormat.of().formatHex(hash.digest()));
            
            String json = JSON.writeValueAsString(result);
            return Response.ok(json, MediaType.APPLICATION_JSON).build();
        } catch (Exception e) {
            return Response.status(400).build();
        }
    }
}
