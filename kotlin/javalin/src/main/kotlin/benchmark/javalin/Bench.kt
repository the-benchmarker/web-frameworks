package benchmark.javalin

import benchmark.contract.Contract
import io.javalin.Javalin
import io.javalin.http.Context

private fun Context.reply(r: Contract.Reply) {
    status(r.status())
    r.contentType()?.let { contentType(it) }
    result(r.body())
}

fun main() {
    Javalin.create { config ->
        config.routes.get("/") { it.reply(Contract.empty(200)) }
        config.routes.get("/user/{id}") { it.reply(Contract.user(it.pathParam("id"))) }
        config.routes.post("/user") { it.reply(Contract.empty(200)) }
        config.routes.get("/serialization") { it.reply(Contract.serialize(it.queryString())) }
        config.routes.post("/deserialization") { ctx ->
            ctx.reply(Contract.deserialize(ctx.contentType(), ctx.queryString(), ctx.bodyInputStream()))
        }
        config.routes.post("/upload") { ctx ->
            val type = ctx.contentType()
            ctx.reply(Contract.upload(type) {
                val files = ctx.uploadedFiles("file").map { file ->
                    Contract.Upload("file", file.filename()) { file.content() }
                }.toMutableList()
                repeat(ctx.formParams("file").size) { files.add(Contract.Upload("file", null) { error("text field") }) }
                files
            })
        }
    }.start(3000)
}
