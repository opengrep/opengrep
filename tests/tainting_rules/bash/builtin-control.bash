x=$(source_cmd)
[ -n "$x" ] || exit 1
# ruleid: builtin-control
sink "$x"

f() {
  y=$(source_cmd)
  [ -n "$y" ] && return 0
  # ruleid: builtin-control
  sink "$y"
  return 1
  # ok: builtin-control
  sink "$y"
}

for i in 1 2; do
  z=$(source_cmd)
  "continue"
  # ok: builtin-control
  sink "$z"
done

c=continue
for i in 1 2; do
  w=$(source_cmd)
  $c
  # ruleid: builtin-control
  sink "$w"
done

exit 0
# ok: builtin-control
sink "$x"
