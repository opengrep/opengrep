f1() {
  # ruleid: stdin-redirections
  sh < <(source_cmd)
}

f2() {
  while read -r l; do
    # ruleid: stdin-redirections
    sink_arg "$l"
  done < <(source_cmd)
}

f3() {
  mapfile -t arr < <(source_cmd)
  # ruleid: stdin-redirections
  sink_arg "${arr[0]}"
}

f4() {
  # ruleid: stdin-redirections
  source_cmd | sh <&0
}

f5() {
  # ruleid: stdin-redirections
  source_cmd | sh 0< /dev/stdin
}

f6() {
  # ok: stdin-redirections
  source_cmd | sh < file
}

f7() {
  # ok: stdin-redirections
  source_cmd | sh <&3
}

f8() {
  x=$(source_cmd >&1)
  # ruleid: stdin-redirections
  eval "$x"
}

f9() {
  x=$(source_cmd > /dev/stdout)
  # ruleid: stdin-redirections
  eval "$x"
}

f10() {
  x=$(source_cmd >&2)
  # ok: stdin-redirections
  eval "$x"
}
