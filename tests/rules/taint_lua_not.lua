if not false then
  -- ruleid: taint_lua_not
  sink(source())
end
if not true then
  -- ok: taint_lua_not
  sink(source())
end
