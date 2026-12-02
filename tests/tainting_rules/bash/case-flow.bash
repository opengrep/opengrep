case $1 in
  a) y=$(source_cmd) ;;
  # ok: case-flow
  b) eval "$y" ;;
esac

case $1 in
  a) u=$(source_cmd) ;&
  # ruleid: case-flow
  b) eval "$u" ;;
esac

for i in 1 2; do
  case $i in
    a) w=$(source_cmd); break ;;
  esac
  w=safe
done
# ruleid: case-flow
eval "$w"

for i in 1 2; do
  case $i in
    a) v=$(source_cmd); continue ;;
  esac
  v=safe
done
# ruleid: case-flow
eval "$v"

for i in 1 2; do
  for j in 1 2; do
    k=$(source_cmd)
    break 2
  done
  k=safe
done
# ruleid: case-flow
eval "$k"
