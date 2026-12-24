package benchmark.springboot

import benchmark.contract.Contract
import jakarta.servlet.http.HttpServletRequest
import org.springframework.boot.autoconfigure.SpringBootApplication
import org.springframework.boot.runApplication
import org.springframework.http.MediaType
import org.springframework.http.ResponseEntity
import org.springframework.web.bind.annotation.*

@SpringBootApplication
class BenchmarkApplication

fun main(args: Array<String>) { runApplication<BenchmarkApplication>(*args) }

@RestController
class BenchmarkController {
    private fun reply(r: Contract.Reply): ResponseEntity<ByteArray> {
        val response = ResponseEntity.status(r.status())
        r.contentType()?.let { response.contentType(MediaType.parseMediaType(it)) }
        return response.body(r.body())
    }
    @GetMapping("/") fun root() = reply(Contract.empty(200))
    @GetMapping("/user/{id}") fun user(@PathVariable id: String) = reply(Contract.user(id))
    @PostMapping("/user") fun create() = reply(Contract.empty(200))
    @GetMapping("/serialization") fun serialize(req: HttpServletRequest) = reply(Contract.serialize(req.queryString))
    @PostMapping("/deserialization") fun deserialize(req: HttpServletRequest) =
        reply(Contract.deserialize(req.contentType, req.queryString, req.inputStream))
    @PostMapping("/upload") fun upload(req: HttpServletRequest) =
        reply(Contract.upload(req.contentType) {
            req.parts.map { part -> Contract.Upload(part.name, part.submittedFileName) { part.inputStream } }
        })
}
