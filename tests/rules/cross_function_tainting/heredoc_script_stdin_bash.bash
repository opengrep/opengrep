source_cmd | sh <<'EOF'
# ok: heredoc-script-stdin
cat | sink
EOF

run() {
  sh <<'EOF'
# ok: heredoc-script-stdin
cat | sink
EOF
}
source_cmd | run

sh <<'EOF'
# ruleid: heredoc-script-stdin
source_cmd | cat | sink
EOF

source_cmd | {
  sh <<'EOF'
EOF
  # ruleid: heredoc-script-stdin
  cat | sink
}
