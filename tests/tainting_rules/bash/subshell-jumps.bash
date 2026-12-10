for i in 1; do
  (break)
  y1=$(source_cmd)
  # ruleid: subshell-jumps
  sink "$y1"
done

while true; do
  y3=$(source_cmd)
  z=$(break)
  # ruleid: subshell-jumps
  sink "$y3"
done

x4=safe
for i in 1 2; do
  ( x4=$(source_cmd); continue )
done
# ok: subshell-jumps
sink "$x4"

f() {
  ( x5=$(source_cmd); return 1 )
  # ok: subshell-jumps
  sink "$x5"
  y5=$(source_cmd)
  # ruleid: subshell-jumps
  sink "$y5"
}

x6=safe
( x6=$(source_cmd); exit 1 )
# ok: subshell-jumps
sink "$x6"

x7=safe
(
  for j in 1 2; do
    x7=$(source_cmd)
    break
  done
  # ruleid: subshell-jumps
  sink "$x7"
)
# ok: subshell-jumps
sink "$x7"

g() {
  y8=$(source_cmd)
  return 0
  # ok: subshell-jumps
  sink "$y8"
}
