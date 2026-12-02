f() {
  x=$(source_cmd)
  echo | exit 0
  # ruleid: pipeline-subshell
  sink "$x"
}

y=$(source_cmd)
y=safe | cat
# ruleid: pipeline-subshell
sink "$y"

z=safe
z=$(source_cmd) | cat
# ok: pipeline-subshell
sink "$z"

w=safe
w=$(source_cmd) &
# ok: pipeline-subshell
sink "$w"

v=safe
coproc { v=$(source_cmd); }
# ok: pipeline-subshell
sink "$v"

g() {
  t=$(source_cmd)
  exit 1 &
  # ruleid: pipeline-subshell
  sink "$t"
}
