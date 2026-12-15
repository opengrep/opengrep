f1() {
  # ruleid: pipeline-compound-output
  source_cmd | while read -r l; do echo "$l"; done | sh
}

f2() {
  # ok: pipeline-compound-output
  source_cmd | while read -r l; do echo "$l" > f; done | sh
}

f3() {
  # ok: pipeline-compound-output
  source_cmd | while read -r l; do echo hi; done | sh
}

f4() {
  # ruleid: pipeline-compound-output
  source_cmd | { cat; echo done; } | sh
}

f5() {
  # ok: pipeline-compound-output
  source_cmd | { cat >&2; echo done; } | sh
}

f6() {
  # ruleid: pipeline-compound-output
  source_cmd | if true; then cat; fi | sh
}

f7() {
  x=$(source_cmd | while read -r l; do echo "$l"; done)
  # ruleid: pipeline-compound-output
  eval "$x"
}

f8() {
  x=$(for i in 1 2; do source_cmd; done)
  # ruleid: pipeline-compound-output
  eval "$x"
}

f9() {
  x=$(source_cmd > f; echo hi)
  # ok: pipeline-compound-output
  eval "$x"
}

f10() {
  # ruleid: pipeline-compound-output
  source_cmd | (cat) | sh
}
