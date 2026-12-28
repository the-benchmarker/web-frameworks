-- Change both captures on every request, independently of the query string.
local org, release, suffix
local threads = 0

function setup(thread)
  threads = threads + 1
  thread:set("tid", threads)
end

function init(args)
  local common = dofile((args[1] or ".") .. "/.load_scripts/common.lua")
  common.configure()
  -- Replay the same capture sequence for hits and final-segment misses.
  suffix = args[2]
  assert(suffix == "summary" or suffix == "history")
  org = (tid or 0) * 1000003
  release = (tid or 0) * 1000033
end

function request()
  org = (org + 7919) % 100000000
  release = (release + 104729) % 100000000
  return wrk.format("GET", string.format(
    "/api/v2/organizations/%08d/projects/active/releases/%08d/builds/%s", org, release, suffix))
end
