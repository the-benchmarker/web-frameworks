package yolo;

import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import io.smallrye.common.annotation.NonBlocking;
import jakarta.ws.rs.*;
import jakarta.ws.rs.core.MediaType;
import jakarta.ws.rs.core.Response;
import org.jboss.resteasy.reactive.RestQuery;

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
import org.jboss.resteasy.reactive.multipart.MultipartFormDataInput;

@Path("/")
public class BenchmarkResource {
    
    private static final ObjectMapper JSON = new ObjectMapper()
        .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS)
        .enable(DeserializationFeature.USE_BIG_DECIMAL_FOR_FLOATS);
    
    private static final Pattern ID_PATTERN = Pattern.compile("[0-9]{8}");
    private static final Pattern SEED_PATTERN = Pattern.compile("[a-z]{8}");
    private static final Pattern BOUNDARY_PATTERN = Pattern.compile(
        "(?:^|;)\\s*boundary=(?:\"([0-9A-Za-z'()+_,./:=? -]{1,70})\"|([0-9A-Za-z'()+_,./:=?-]{1,70}))\\s*(?=;|$)",
        Pattern.CASE_INSENSITIVE);

    @GET
    @Path("/")
    @Produces(MediaType.TEXT_PLAIN)
    @NonBlocking
    public String root() {
        return "";
    }

    @GET
    @Path("/user/{id}")
    @Produces(MediaType.APPLICATION_JSON)
    @NonBlocking
    public Response userId(String id) {
        if (id != null && ID_PATTERN.matcher(id).matches()) {
            String json = "{\"id\":\"" + id + "\"}";
            return Response.ok(json, MediaType.APPLICATION_JSON).build();
        }
        return Response.status(400).build();
    }

    @POST
    @Path("/user")
    @Produces(MediaType.TEXT_PLAIN)
    @NonBlocking
    public String user() {
        return "";
    }

    @GET
    @Path("/serialization")
    @Produces(MediaType.APPLICATION_JSON)
    @NonBlocking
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
    @Consumes({"application/json", "text/x-json", "application/jsonrequest", "application/*+json"})
    @Produces(MediaType.APPLICATION_JSON)
    @NonBlocking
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
    @NonBlocking
    public Response upload(MultipartFormDataInput input) {
        // Quarkus has multipart support via resteasy-reactive
        // Need to implement file extraction
        return Response.status(501).build();
    }
}
