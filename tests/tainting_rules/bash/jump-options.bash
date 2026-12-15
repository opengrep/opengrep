f() {
  a=$(source_cmd)
  return -- 3
  # ok: jump-options
  sink "$a"
}

g() {
  b=$(source_cmd)
  exit -- 3
  # ok: jump-options
  sink "$b"
}

h() {
  c=$(source_cmd)
  return --help
  # ruleid: jump-options
  sink "$c"
}

k() {
  for i in 1 2; do
    d=$(source_cmd)
    break --help
    # ruleid: jump-options
    sink "$d"
  done
}

m() {
  for i in 1 2; do
    e=$(source_cmd)
    continue --help
    # ruleid: jump-options
    sink "$e"
  done
}

n() {
  f=$(source_cmd)
  return --he"lp"
  # ruleid: jump-options
  sink "$f"
}

o() {
  for i in 1 2; do
    for j in 1 2; do
      g=$(source_cmd)
      break "-"- 2
    done
    # ok: jump-options
    sink "$g"
  done
}

p() {
  for i in 1 2; do
    for j in 1 2; do
      h=$(source_cmd)
      break 2""
    done
    # ok: jump-options
    sink "$h"
  done
  # ruleid: jump-options
  sink "$h"
}

q() {
  k=$(source_cmd)
  exit foo
  # ruleid: jump-options
  sink "$k"
}

r() {
  level=1
  for i in 1 2; do
    for j in 1 2; do
      l=$(source_cmd)
      break "$level"
    done
    # ruleid: jump-options
    sink "$l"
  done
}

s() {
  for i in 1 2; do
    for j in 1 2; do
      t=$(source_cmd)
      break $'\v2'
    done
    # ok: jump-options
    sink "$t"
  done
  # ruleid: jump-options
  sink "$t"
}

u() {
  for i in 1 2; do
    for j in 1 2; do
      v=$(source_cmd)
      break 4611686018427387904
    done
    # ok: jump-options
    sink "$v"
  done
  # ruleid: jump-options
  sink "$v"
}

w() {
  x=$(source_cmd)
  exit $'\v3'
  # ok: jump-options
  sink "$x"
}

y() {
  z=$(source_cmd)
  exit 4611686018427387904
  # ok: jump-options
  sink "$z"
}
