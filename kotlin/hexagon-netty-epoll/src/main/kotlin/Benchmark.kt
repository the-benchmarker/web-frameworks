package com.hexagonkt

import com.hexagonkt.http.model.ContentType
import com.hexagonkt.http.server.HttpServerSettings
import com.hexagonkt.http.server.netty.epoll.NettyEpollServerAdapter
import com.hexagonkt.http.server.serve
import java.net.InetAddress
import benchmark.contract.Contract
import com.hexagontk.http.handlers.HttpContext
import java.io.ByteArrayInputStream

private fun HttpContext.reply(result: Contract.Reply): HttpContext =
    send(status = result.status(), body = result.body(),
        contentType = result.contentType()?.let { ContentType(it) })

private fun HttpContext.contentTypeHeader() = request.headers.getText("content-type")

fun main() {
    val adapter = NettyEpollServerAdapter(executorThreads = 0, keepAliveHandler = true, httpAggregatorHandler = true, chunkedHandler = true, enableWebsockets = false)
    val settings = HttpServerSettings(InetAddress.getByName("0.0.0.0"), 3000)
    serve(adapter, settings) {
        get { reply(Contract.empty(200)) }
        get("/user/{id}") { reply(Contract.user(pathParameters["id"])) }
        post("/user") { reply(Contract.empty(200)) }
        get("/serialization") { reply(Contract.serialize(uri.rawQuery)) }
        post("/deserialization") {
            val bytes = request.body as? ByteArray ?: byteArrayOf()
            reply(Contract.deserialize(contentTypeHeader(), uri.rawQuery, ByteArrayInputStream(bytes)))
        }
        post("/upload") {
            reply(Contract.upload(contentTypeHeader()) {
                parts.map { part ->
                    val bytes = when (val value = part.body) {
                        is ByteArray -> value
                        else -> value.toString().toByteArray()
                    }
                    Contract.Upload(part.name, part.submittedFileName) { ByteArrayInputStream(bytes) }
                }
            })
        }
    }
}
