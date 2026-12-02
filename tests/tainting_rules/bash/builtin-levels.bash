for i in 1 2; do
  for j in 1 2; do
    a=$(source_cmd)
    break 5
  done
  a=safe
done
# ruleid: builtin-levels
sink "$a"

for i in 1 2; do
  for j in 1 2; do
    b=$(source_cmd)
    break 1
  done
  b=safe
done
# ok: builtin-levels
sink "$b"

h() {
  c=$(source_cmd)
  x=1 return
  # ok: builtin-levels
  sink "$c"
}

k() {
  d=$(source_cmd)
  IFS= exit
  # ok: builtin-levels
  sink "$d"
}

e=$(source_cmd)
until [ -n "$e" ]; do
  # ruleid: builtin-levels
  sink "$e"
  e=safe
done
