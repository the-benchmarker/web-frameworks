-- POST /user with an empty text/plain body, the request the v1 routing
-- feature sends. Built once in init, so every request is the same.
function init(args)
  local root = args[1] or "."
  local common = dofile(root .. "/.load_scripts/common.lua")
  common.configure()
  wrk.method = "POST"
  wrk.headers["Content-Type"] = "text/plain"
  wrk.body = ""
end
