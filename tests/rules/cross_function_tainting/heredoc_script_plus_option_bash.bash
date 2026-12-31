V=$(source_cmd)
export V
env +n sh <<'EOF'
# ok: heredoc-script-plus-option
sink "$V"
EOF
env -u W sh <<'EOF'
# ruleid: heredoc-script-plus-option
sink "$V"
EOF
