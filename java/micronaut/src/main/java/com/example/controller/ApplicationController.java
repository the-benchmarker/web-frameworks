package com.example.controller;

import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import io.micronaut.core.annotation.NonBlocking;
import io.micronaut.http.HttpRequest;
import io.micronaut.http.HttpResponse;
import io.micronaut.http.MediaType;
import io.micronaut.http.annotation.Body;
import io.micronaut.http.annotation.Controller;
import io.micronaut.http.annotation.Get;
import io.micronaut.http.annotation.Post;
import io.micronaut.http.annotation.Produces;
import io.micronaut.http.annotation.QueryValue;

import java.io.InputStream;
import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;

@Controller
@NonBlocking
public class ApplicationController {
  
  private static final ObjectMapper JSON = new ObjectMapper()
      .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS)
      .enable(DeserializationFeature.USE_BIG_DECIMAL_FOR_FLOATS);
  
  private static final Pattern ID_PATTERN = Pattern.compile("[0-9]{8}");
  private static final Pattern SEED_PATTERN = Pattern.compile("[a-z]{8}");

  @Get(produces = MediaType.TEXT_PLAIN)
  public String index() {
    return "";
  }

  @Get(uri = "/user/{id}")
  @Produces(MediaType.APPLICATION_JSON)
  public HttpResponse<Map<String, String>> getUser(String id) {
    if (id != null && ID_PATTERN.matcher(id).matches()) {
      return HttpResponse.ok(Map.of("id", id));
    }
    return HttpResponse.badRequest();
  }

  @Post(uri = "/user", consumes = MediaType.TEXT_PLAIN)
  public String post() {
    return "";
  }

  @Get(uri = "/serialization")
  @Produces(MediaType.APPLICATION_JSON)
  public HttpResponse<List<Map<String, String>>> serialization(@QueryValue String seed) {
    if (seed == null || !SEED_PATTERN.matcher(seed).matches()) {
      return HttpResponse.badRequest();
    }
    List<Map<String, String>> result = new ArrayList<>(100);
    for (int i = 0; i < 100; i++) {
      result.add(Map.of("seed", seed));
    }
    return HttpResponse.ok(result);
  }

  @Post(uri = "/deserialization")
  @Produces(MediaType.APPLICATION_JSON)
  public HttpResponse<Map<String, Object>> deserialization(HttpRequest<?> request, @Body byte[] body) {
    String contentType = request.headers().get("Content-Type");
    String mediaType = media(contentType);
    if (!mediaType.equals("application/json") && 
        !mediaType.equals("text/x-json") &&
        !mediaType.equals("application/jsonrequest") &&
        !mediaType.endsWith("+json")) {
      return HttpResponse.status(415);
    }
    
    if (body == null || body.length == 0) {
      return HttpResponse.badRequest();
    }
    
    try {
      JsonNode root = JSON.readTree(body);
      JsonNode items = root == null ? null : root.get("items");
      if (items == null || !items.isArray() || items.size() != 100) {
        return HttpResponse.badRequest();
      }
      long checksum = 0;
      for (JsonNode item : items) {
        JsonNode id = item.isObject() ? item.get("id") : null;
        if (id == null || !id.isNumber()) {
          return HttpResponse.badRequest();
        }
        BigDecimal value = id.decimalValue();
        if (value.signum() < 0 || value.compareTo(BigDecimal.valueOf(1000000)) > 0) {
          return HttpResponse.badRequest();
        }
        checksum += value.longValueExact();
      }
      var result = new LinkedHashMap<String, Object>();
      result.put("count", 100);
      result.put("checksum", checksum);
      return HttpResponse.ok(result);
    } catch (Exception e) {
      return HttpResponse.badRequest();
    }
  }

  @Post(uri = "/upload", consumes = MediaType.MULTIPART_FORM_DATA)
  @Produces(MediaType.APPLICATION_JSON)
  public HttpResponse<Map<String, Object>> upload() {
    // Micronaut has multipart support but need to implement
    return HttpResponse.notImplemented();
  }

  private static String media(String type) {
    return type == null ? "" : type.split(";", 2)[0].trim().toLowerCase(java.util.Locale.ROOT);
  }
}
