rm() {
  # ruleid: heredoc-script-functions
  mysql db
}

sh <<'EOF'
source_cmd | rm -f /tmp/x
EOF

export -f rm

bash <<'EOF'
source_cmd | rm -f /tmp/y
EOF
