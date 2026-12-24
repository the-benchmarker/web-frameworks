package benchmark.springboot;

import jakarta.servlet.http.HttpServletRequest;
import java.util.ArrayList;
import org.springframework.boot.SpringApplication;
import org.springframework.boot.autoconfigure.SpringBootApplication;
import org.springframework.http.MediaType;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

@SpringBootApplication
public class BenchmarkApplication {
    public static void main(String[] args) { SpringApplication.run(BenchmarkApplication.class, args); }

    @RestController
    public static class BenchmarkController {
        private ResponseEntity<byte[]> reply(Contract.Reply r) {
            var response = ResponseEntity.status(r.status());
            if (r.contentType() != null) response.contentType(MediaType.parseMediaType(r.contentType()));
            return r.body().length == 0 ? response.build() : response.body(r.body());
        }
        @GetMapping("/") public ResponseEntity<byte[]> root() { return reply(Contract.empty(200)); }
        @GetMapping("/user/{id}") public ResponseEntity<byte[]> user(@PathVariable String id) {
            return reply(Contract.user(id));
        }
        @PostMapping("/user") public ResponseEntity<byte[]> create() { return reply(Contract.empty(200)); }
        @GetMapping("/serialization") public ResponseEntity<byte[]> serialize(HttpServletRequest req) {
            return reply(Contract.serialize(req.getQueryString()));
        }
        @PostMapping("/deserialization") public ResponseEntity<byte[]> deserialize(HttpServletRequest req) throws Exception {
            return reply(Contract.deserialize(req.getContentType(), req.getQueryString(), req.getInputStream()));
        }
        @PostMapping("/upload") public ResponseEntity<byte[]> upload(HttpServletRequest req) {
            return reply(Contract.upload(req.getContentType(), () -> {
                var parts = new ArrayList<Contract.Upload>();
                for (var part : req.getParts())
                    parts.add(new Contract.Upload(part.getName(), part.getSubmittedFileName(), part::getInputStream));
                return parts;
            }));
        }
    }
}
