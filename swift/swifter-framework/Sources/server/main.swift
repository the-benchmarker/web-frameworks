import Swifter
import Dispatch

let server = HttpServer()

server.GET["/"] = { _ in
    return HttpResponse.ok(.text(""))
}

server.GET["/user/:id"] = { request in
    let userId = request.params[":id"] ?? ""
    return HttpResponse.ok(.text("\(userId)"))
}

server.POST["/user"] = { _ in
    return HttpResponse.ok(.text(""))
}

let semaphore = DispatchSemaphore(value: 0)
do {
  try server.start(3000, forceIPv4: true)
  semaphore.wait()
} catch {
  print("Server start error: \(error)")
  semaphore.signal()
}
