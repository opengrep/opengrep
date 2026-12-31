V=$(source_cmd)
export V
exec -ac sh <<'EOF'
# ruleid: heredoc-script-exec-clear
sink "$V"
EOF
exec -a -c sh <<'EOF'
# ruleid: heredoc-script-exec-clear
sink "$V"
EOF
exec -cl sh <<'EOF'
# ok: heredoc-script-exec-clear
sink "$V"
EOF
exec -c sh <<'EOF'
# ok: heredoc-script-exec-clear
sink "$V"
EOF
