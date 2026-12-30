package benchmark.io.activej.http;

import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import io.activej.bytebuf.ByteBuf;
import io.activej.config.Config;
import io.activej.http.AsyncServlet;
import io.activej.http.HttpResponse;
import io.activej.http.RoutingServlet;
import io.activej.inject.annotation.Provides;
import io.activej.inject.module.AbstractModule;
import io.activej.inject.module.Module;
import io.activej.launchers.http.MultithreadedHttpServerLauncher;
import io.activej.worker.annotation.Worker;

import java.math.BigDecimal;
import java.net.InetSocketAddress;
import java.net.URLDecoder;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;

import static io.activej.bytebuf.ByteBufStrings.encodeAscii;
import static io.activej.bytebuf.ByteBufStrings.wrapAscii;
import static io.activej.config.Config.ofSystemProperties;
import static io.activej.config.converter.ConfigConverters.ofInetSocketAddress;
import static io.activej.http.HttpMethod.GET;
import static io.activej.http.HttpMethod.POST;

public final class Main extends MultithreadedHttpServerLauncher {
	private static final int PORT = 3000;
	private static final ObjectMapper JSON = new ObjectMapper()
		.enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS)
		.enable(DeserializationFeature.USE_BIG_DECIMAL_FOR_FLOATS);
	
	private static final Pattern ID_PATTERN = Pattern.compile("[0-9]{8}");
	private static final Pattern SEED_PATTERN = Pattern.compile("[a-z]{8}");
	private static final Pattern BOUNDARY_PATTERN = Pattern.compile(
		"(?:^|;)\\s*boundary=(?:\"([0-9A-Za-z'()+_,./:=? -]{1,70})\"|([0-9A-Za-z'()+_,./:=?-]{1,70}))\\s*(?=;|$)",
		Pattern.CASE_INSENSITIVE);

	@Provides
	@Worker
	AsyncServlet mainServlet() {
		return RoutingServlet.create()
				.map(GET, "/", request -> HttpResponse.ok200())
				.map(GET, "/user/:id", request -> {
					String id = request.getPathParameter("id");
					if (id != null && ID_PATTERN.matcher(id).matches()) {
						String json = "{\"id\":\"" + id + "\"}";
						return HttpResponse.ok200()
							.withHeader(io.activej.http.HttpHeaders.CONTENT_TYPE, io.activej.http.HttpHeaderValue.of("application/json"))
							.withBody(encodeAscii(json));
					}
					return HttpResponse.ofCode(400);
				})
				.map(POST, "/user", request -> HttpResponse.ok200())
				.map(GET, "/serialization", request -> {
					String query = request.getQuery();
					try {
						if (query == null || query.contains("&")) {
							return HttpResponse.ofCode(400);
						}
						String[] pair = query.split("=", 2);
						if (pair.length != 2 || !URLDecoder.decode(pair[0], StandardCharsets.UTF_8).equals("seed")) {
							return HttpResponse.ofCode(400);
						}
						String seed = URLDecoder.decode(pair[1], StandardCharsets.UTF_8);
						if (!SEED_PATTERN.matcher(seed).matches()) {
							return HttpResponse.ofCode(400);
						}
						StringBuilder json = new StringBuilder("[");
						for (int i = 0; i < 100; i++) {
							if (i > 0) json.append(",");
							json.append("{\"seed\":\"").append(seed).append("\"}");
						}
						json.append("]");
						return HttpResponse.ok200()
							.withHeader(io.activej.http.HttpHeaders.CONTENT_TYPE, io.activej.http.HttpHeaderValue.of("application/json"))
							.withBody(encodeAscii(json.toString()));
					} catch (IllegalArgumentException e) {
						return HttpResponse.ofCode(400);
					}
				})
				.map(POST, "/deserialization", request -> {
					String contentType = request.getHeader(io.activej.http.HttpHeaders.CONTENT_TYPE);
					String query = request.getQuery();
					
					if (query != null && !query.isEmpty()) {
						return HttpResponse.ofCode(400);
					}
					
					String mediaType = media(contentType);
					if (!mediaType.equals("application/json") && 
					    !mediaType.equals("text/x-json") &&
					    !mediaType.equals("application/jsonrequest") &&
					    !mediaType.endsWith("+json")) {
						return HttpResponse.ofCode(415);
					}
					
					try {
						ByteBuf body = request.loadBody().getResult();
						JsonNode root = JSON.readTree(body.asString(StandardCharsets.UTF_8));
						JsonNode items = root == null ? null : root.get("items");
						if (items == null || !items.isArray() || items.size() != 100) {
							return HttpResponse.ofCode(400);
						}
						long checksum = 0;
						for (JsonNode item : items) {
							JsonNode id = item.isObject() ? item.get("id") : null;
							if (id == null || !id.isNumber()) {
								return HttpResponse.ofCode(400);
							}
							BigDecimal value = id.decimalValue();
							if (value.signum() < 0 || value.compareTo(BigDecimal.valueOf(1000000)) > 0) {
								return HttpResponse.ofCode(400);
							}
							checksum += value.longValueExact();
						}
						String json = "{\"count\":100,\"checksum\":" + checksum + "}";
						return HttpResponse.ok200()
							.withHeader(io.activej.http.HttpHeaders.CONTENT_TYPE, io.activej.http.HttpHeaderValue.of("application/json"))
							.withBody(encodeAscii(json));
					} catch (Exception e) {
						return HttpResponse.ofCode(400);
					}
				})
				.map(POST, "/upload", request -> {
					String contentType = request.getHeader(io.activej.http.HttpHeaders.CONTENT_TYPE);
					
					String mediaType = media(contentType);
					if (!mediaType.equals("multipart/form-data")) {
						return HttpResponse.ofCode(415);
					}
					
					if (!BOUNDARY_PATTERN.matcher(contentType).find()) {
						return HttpResponse.ofCode(400);
					}
					
					// ActiveJ doesn't have built-in multipart support
					// For now, return 501 Not Implemented
					return HttpResponse.ofCode(501);
				});
	}

	@Override
	protected Module getOverrideModule() {
		return new AbstractModule() {
			@Provides
			Config config() {
				return Config.create()
						.with("http.listenAddresses", Config.ofValue(ofInetSocketAddress(), new InetSocketAddress(PORT)))
						.with("workers", "" + Runtime.getRuntime().availableProcessors())
						.overrideWith(ofSystemProperties("config"));
			}
		};
	}

	public static void main(String[] args) throws Exception {
		new Main().launch(args);
	}
	
	private static String media(String type) {
		return type == null ? "" : type.split(";", 2)[0].trim().toLowerCase(java.util.Locale.ROOT);
	}
}
