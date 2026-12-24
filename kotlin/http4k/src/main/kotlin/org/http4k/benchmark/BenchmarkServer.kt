package org.http4k.benchmark

import benchmark.contract.Contract
import org.http4k.core.*
import org.http4k.core.Method.GET
import org.http4k.core.Method.POST
import org.http4k.routing.*
import org.http4k.server.Undertow
import org.http4k.server.asServer

private fun reply(r: Contract.Reply): Response {
    val response = Response(Status(r.status(), "")).body(r.body())
    return r.contentType()?.let { response.header("Content-Type", it) } ?: response
}

fun BenchmarkApp() = routes(
    "/" bind GET to { _: Request -> reply(Contract.empty(200)) },
    "/user/{id}" bind GET to { req: Request -> reply(Contract.user(req.path("id"))) },
    "/user" bind POST to { _: Request -> reply(Contract.empty(200)) },
    "/serialization" bind GET to { req: Request -> reply(Contract.serialize(req.uri.query?.let { req.uri.toString().substringAfter('?') })) },
    "/deserialization" bind POST to { req: Request ->
        reply(Contract.deserialize(req.header("Content-Type"), req.uri.query, req.body.stream))
    },
    "/upload" bind POST to { req: Request ->
        val type = req.header("Content-Type")
        val result = try {
            Contract.upload(type) {
                val form = MultipartFormBody.from(req)
                try {
                    val files = form.files("file").map { file ->
                        Contract.Upload("file", file.filename) { file.content }
                    }.toMutableList()
                    repeat(form.fields("file").size) { files.add(Contract.Upload("file", null) { error("text field") }) }
                    // Copy each file before the form closes its backing streams.
                    files.map { part ->
                        if (part.filename() == null) part else {
                            val bytes = part.source().open().use { it.readBytes() }
                            Contract.Upload(part.name(), part.filename()) { bytes.inputStream() }
                        }
                    }
                } finally { form.close() }
            }
        } catch (_: Exception) { Contract.empty(400) }
        reply(result)
    }
)

fun main() {
    BenchmarkApp().asServer(Undertow(3000)).start()
}
