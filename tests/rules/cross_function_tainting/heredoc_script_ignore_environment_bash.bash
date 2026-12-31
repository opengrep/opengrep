V=$(source_cmd)
export V
env sh <<'EOF'
# ruleid: heredoc-script-ignore-environment
sink "$V"
EOF
env -i sh <<'EOF'
# ok: heredoc-script-ignore-environment
sink "$V"
EOF
env - sh <<'EOF'
# ok: heredoc-script-ignore-environment
sink "$V"
EOF
env --ignore-environment sh <<'EOF'
# ok: heredoc-script-ignore-environment
sink "$V"
EOF
