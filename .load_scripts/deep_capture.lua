-- Change both captures on every request, independently of the query string.
local org, release
local threads = 0

function setup(thread)
  threads = threads + 1
  thread:set("tid", threads)
end

function init(args)
  local common = dofile((args[1] or ".") .. "/.load_scripts/common.lua")
  common.configure()
  org = (tid or 0) * 1000003
  release = (tid or 0) * 1000033
end

function request()
  org = (org + 7919) % 100000000
  release = (release + 104729) % 100000000
  return wrk.format("GET", string.format(
    "/api/v2/organizations/%08d/projects/active/releases/%08d/builds/summary", org, release))
end
