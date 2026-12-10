f1() {
  read -p "$(source_cmd)" v
  # ok: command-output
  sink_arg "$v"
}

f2() {
  read -t "$(source_cmd)" v < /dev/null
  # ok: command-output
  sink_arg "$v"
}

f3() {
  mapfile -C "$(source_cmd)" -c 1 arr
  # ok: command-output
  sink_arg "${arr[0]}"
}

f4() {
  x=$(source_cmd)
  y=$(printf -v z '%s' "$x")
  # ok: command-output
  sink_arg "$y"
}

f5() {
  x=$(source_cmd)
  y=$(export z="$x")
  # ok: command-output
  sink_arg "$y"
}

f6() {
  x=$(source_cmd)
  y=$(declare -p x)
  # ruleid: command-output
  sink_arg "$y"
}

f7() {
  y=$(source_cmd; local z=1)
  # ruleid: command-output
  eval "$y"
}

f8() {
  x=$(exec source_cmd)
  # ruleid: command-output
  eval "$x"
}

f9() {
  x=$(command source_cmd)
  # ruleid: command-output
  eval "$x"
}

f10() {
  # ruleid: command-output
  source_cmd | sudo sh
}

f11() {
  x=$(source_cmd)
  y=$(printf '%s' "$x")
  # ruleid: command-output
  sink_arg "$y"
}
