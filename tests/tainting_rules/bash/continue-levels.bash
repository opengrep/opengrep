for i in 1 2; do
  for j in $js; do
    y=$(source_cmd)
    continue 2
    y=safe
  done
  # ruleid: continue-levels
  sink "$y"
done

for i in 1 2; do
  for j in 1 2; do
    w=$(source_cmd)
    continue 2
  done
  w=safe
done
# ruleid: continue-levels
sink "$w"

for i in 1 2; do
  for j in 1 2; do
    v=$(source_cmd)
    continue
  done
  v=safe
done
# ok: continue-levels
sink "$v"
