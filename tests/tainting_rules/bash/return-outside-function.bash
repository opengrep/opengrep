a=$(source_cmd)
return 0
# ruleid: return-outside-function
sink "$a"

f() {
  b=$(source_cmd)
  return 0
  # ok: return-outside-function
  sink "$b"
}

g() {
  sh <<'EOF'
c=$(source_cmd)
return 0
# ruleid: return-outside-function
sink "$c"
EOF
}
