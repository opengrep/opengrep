V=$(source_cmd)
export V
command sh -v <<'EOF'
# ruleid: heredoc-script-command-option
sink "$V"
EOF
command -v sh <<'EOF'
# ok: heredoc-script-command-option
sink "$V"
EOF
