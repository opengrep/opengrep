f() {
  for i in 1 2; do
    for j in 1 2; do
      a=$(source_cmd)
      break 0x2
    done
    # ok: break-level-number
    sink "$a"
  done
  # ok: break-level-number
  sink "$a"
}

g() {
  for i in 1 2; do
    for j in 1 2; do
      b=$(source_cmd)
      break +2
    done
    # ok: break-level-number
    sink "$b"
  done
  # ruleid: break-level-number
  sink "$b"
}

h() {
  for i in 1 2; do
    for j in 1 2; do
      c=$(source_cmd)
      break 0
    done
    # ok: break-level-number
    sink "$c"
  done
  # ruleid: break-level-number
  sink "$c"
}

k() {
  for i in 1 2; do
    for j in 1 2; do
      d=$(source_cmd)
      break 1
    done
    # ruleid: break-level-number
    sink "$d"
  done
}

m() {
  for i in 1 2; do
    for j in 1 2; do
      e=$(source_cmd)
      break -- 2
    done
    # ok: break-level-number
    sink "$e"
  done
  # ruleid: break-level-number
  sink "$e"
}

n() {
  for i in 1 2; do
    f=$(source_cmd)
    break --
  done
  # ruleid: break-level-number
  sink "$f"
}
