import std/[os, times]
import cps/runtime
import cps/mt
import cps/http/server/dsl
import cps/http/server/server

proc startShard(shardId: int) {.gcsafe.} =
  {.cast(gcsafe).}:
    # HTTP dates have one-second precision. Each shard formats its own value.
    var dateSecond: int64
    var dateValue: string
    proc httpDate(): string =
      let now = getTime()
      if dateValue.len == 0 or now.toUnix() != dateSecond:
        dateValue = now.utc().format("ddd, dd MMM yyyy HH:mm:ss 'GMT'")
        dateSecond = now.toUnix()
      dateValue

    let handler = router:
      get "/":
        respond 200, "", @[("Date", httpDate())]

      get "/user/{id}":
        respond 200, pathParams["id"], @[("Date", httpDate())]

      post "/user":
        respond 200, "", @[("Date", httpDate())]

    let server = newHttpServer(
      handler,
      host = "0.0.0.0",
      port = 3000,
      enableHttp2 = false,
      reusePort = true,
      tcpNoDelay = true
    )
    server.bindAndListen()
    discard server.start()

proc main() =
  let runtime = newMultiThreadRuntime()
  setMainRuntime(runtime)
  setCurrentRuntime(runtime)
  runtime.startMtIoShards(startShard)
  while true:
    sleep(1000)

main()
