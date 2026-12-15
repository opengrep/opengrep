secret=$(source_cmd)
token=$(source_cmd)

sh <<'EOF'
# ruleid: heredoc-script-exported
sink "$secret"
# ok: heredoc-script-exported
sink "$token"
EOF

export secret
