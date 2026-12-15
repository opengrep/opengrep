f1() {
  # ok: stdin-ignored
  source_cmd | rm -f /tmp/f
}

f2() {
  # ruleid: stdin-ignored
  source_cmd | /bin/rm -f /tmp/f
}

f3() {
  # ok: stdin-ignored
  source_cmd | chmod 644 /tmp/f
}

f4() {
  x=$(source_cmd)
  # ruleid: stdin-ignored
  rm -f "$x"
}

f6() {
  # ruleid: stdin-ignored
  source_cmd | mysql db
}

f7() {
  # ruleid: stdin-ignored
  source_cmd | eval 'read -r v'
}

f8() {
  # ok: stdin-ignored
  source_cmd | exec 3< /tmp/f
}

f9() {
  # ruleid: stdin-ignored
  source_cmd | exec mysql db
}

f10() {
  # ok: stdin-ignored
  source_cmd | command -v mysql
}

f11() {
  # ruleid: stdin-ignored
  source_cmd | command mysql db
}
