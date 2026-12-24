package benchmark

import benchmark.contract.Contract
import io.jooby.Context
import io.jooby.ExecutionMode.EVENT_LOOP
import io.jooby.ServerOptions
import io.jooby.kt.Kooby
import io.jooby.kt.runApp
import io.jooby.netty.NettyServer

private fun Context.reply(r: Contract.Reply): Context {
    setResponseCode(r.status())
    r.contentType()?.let { setResponseType(it) }
    return send(r.body())
}

class App : Kooby({
    get("/") { ctx.reply(Contract.empty(200)) }
    get("/user/{id}") { ctx.reply(Contract.user(ctx.path("id").value())) }
    post("/user") { ctx.reply(Contract.empty(200)) }
    get("/serialization") { ctx.reply(Contract.serialize(ctx.queryString())) }
    post("/deserialization") {
        ctx.reply(Contract.deserialize(ctx.header("Content-Type").valueOrNull(), ctx.queryString(), ctx.body().stream()))
    }
    post("/upload") {
        val type = ctx.header("Content-Type").valueOrNull()
        ctx.reply(Contract.upload(type) {
            val form = ctx.form()
            val files = form.files("file").map { file ->
                Contract.Upload(file.name, file.fileName) { file.stream() }
            }.toMutableList()
            repeat(form.get("file").toList().size) { files.add(Contract.Upload("file", null) { error("text field") }) }
            files
        })
    }
})

fun main(args: Array<String>) {
    val options = ServerOptions().apply { port = 3000; defaultHeaders = false }
    runApp(args, NettyServer(options), EVENT_LOOP, ::App)
}
