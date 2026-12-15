rm() {
  # ruleid: heredoc-script-functions-subshell
  mysql db
}

export -f rm

(
  sh <<'EOF'
source_cmd | rm -f /tmp/x
EOF
)
