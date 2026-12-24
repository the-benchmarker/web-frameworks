package com.example.plugins

import benchmark.contract.Contract
import io.ktor.http.*
import io.ktor.http.content.*
import io.ktor.server.application.*
import io.ktor.server.request.*
import io.ktor.server.response.*
import io.ktor.server.routing.*
import io.ktor.utils.io.core.*
import kotlinx.io.readByteArray
import java.io.ByteArrayInputStream

private suspend fun ApplicationCall.reply(r: Contract.Reply) {
    respondBytes(r.body(), r.contentType()?.let { ContentType.parse(it) }, HttpStatusCode.fromValue(r.status()))
}

fun Application.configureRouting() {
    routing {
        get("/") { call.reply(Contract.empty(200)) }
        get("/user/{id}") { call.reply(Contract.user(call.parameters["id"])) }
        post("/user") { call.reply(Contract.empty(200)) }
        get("/serialization") { call.reply(Contract.serialize(call.request.uri.substringAfter('?', ""))) }
        post("/deserialization") {
            val type = call.request.headers[HttpHeaders.ContentType]
            val bytes = call.receive<ByteArray>()
            call.reply(Contract.deserialize(type, call.request.uri.substringAfter('?', ""), ByteArrayInputStream(bytes)))
        }
        post("/upload") {
            val type = call.request.headers[HttpHeaders.ContentType]
            val result = try {
                if (type?.substringBefore(';')?.trim()?.lowercase() != "multipart/form-data") {
                    Contract.empty(415)
                } else {
                    val parts = mutableListOf<Contract.Upload>()
                    val multipart = call.receiveMultipart()
                    multipart.forEachPart { part ->
                        try {
                            when (part) {
                                is PartData.FileItem -> {
                                    val bytes = part.provider().readRemaining().readByteArray()
                                    parts.add(Contract.Upload(part.name, part.originalFileName) { ByteArrayInputStream(bytes) })
                                }
                                is PartData.FormItem -> parts.add(Contract.Upload(part.name, null) { error("text field") })
                                else -> Unit
                            }
                        } finally { part.dispose() }
                    }
                    Contract.upload(type) { parts }
                }
            } catch (_: Exception) { Contract.empty(400) }
            call.reply(result)
        }
    }
}
