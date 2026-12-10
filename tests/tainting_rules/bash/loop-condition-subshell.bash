f() {
  x=$(source_cmd)
  while ( x=safe; return 1 ); do
    :
  done
  # ruleid: loop-condition-subshell
  sink "$x"
}

g() {
  until ( return 0 ); do
    z=$(source_cmd)
  done
  # ruleid: loop-condition-subshell
  sink "$z"
}

h() {
  w=$(source_cmd)
  while ( w=$(source_cmd); return 1 ); do
    :
  done
  w=safe
  # ok: loop-condition-subshell
  sink "$w"
}
