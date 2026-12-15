V=$(source_cmd)
export V
/usr/bin/env sh <<'EOF'
# ruleid: heredoc-script-wrapper-path
sink "$V"
EOF
/opt/bin/env sh <<'EOF'
# ok: heredoc-script-wrapper-path
sink "$V"
EOF
/usr/bin/timeout 5 sh <<'EOF'
# ruleid: heredoc-script-wrapper-path
sink "$V"
EOF
/usr/bin/timeout sh <<'EOF'
# ok: heredoc-script-wrapper-path
sink "$V"
EOF
