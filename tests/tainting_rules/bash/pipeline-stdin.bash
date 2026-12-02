f1() {
  # ruleid: pipeline-stdin
  source_cmd | cat | sink
}

f2() {
  source_cmd | while read -r l; do
    # ruleid: pipeline-stdin
    sink_arg "$l"
  done
}

f3() {
  q=$(source_cmd | tr a b)
  # ruleid: pipeline-stdin
  sink_arg "$q"
}

f4() {
  x=$(source_cmd)
  # ruleid: pipeline-stdin
  sink <<< "$x"
}

f5() {
  x=$(source_cmd)
  # ruleid: pipeline-stdin
  sink <<EOF
$x
EOF
}

f6() {
  q=$(source_cmd | sanitize)
  # ok: pipeline-stdin
  sink_arg "$q"
}

f7() {
  # ok: pipeline-stdin
  echo hi | sink
}

f8() {
  source_cmd > f
  # ok: pipeline-stdin
  cat g | sink
}

f9() {
  v=safe
  source_cmd | { read -r v; }
  # ok: pipeline-stdin
  sink_arg "$v"
}

f10() {
  x=$(source_cmd)
  # ok: pipeline-stdin
  sink < file <<< safe
}

f11() {
  # ok: pipeline-stdin
  source_cmd | sink < file
}

f12() {
  # ruleid: pipeline-stdin
  source_cmd | sink 3< file
  # ruleid: pipeline-stdin
  source_cmd | sink 0< /dev/stdin <<< "$(source_cmd)"
}

f13() {
  source_cmd | mapfile -t lines
  # ok: pipeline-stdin
  sink_arg "${lines[0]}"
}

f14() {
  source_cmd | {
    mapfile -t lines
    # ruleid: pipeline-stdin
    sink_arg "${lines[0]}"
  }
}

f15() {
  source_cmd | {
    read -ra words
    # ruleid: pipeline-stdin
    sink_arg "${words[1]}"
  }
}

f16() {
  source_cmd | {
    read -u 3 v
    # ok: pipeline-stdin
    sink_arg "$v" < /dev/null
  }
}
