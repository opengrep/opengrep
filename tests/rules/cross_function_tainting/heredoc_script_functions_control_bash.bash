chmod() {
  # ok: heredoc-script-functions-control
  mysql db
}

sh <<'EOF'
source_cmd | chmod 600 /tmp/x
EOF
