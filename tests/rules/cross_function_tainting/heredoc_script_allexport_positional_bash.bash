set -- -a
key=$(source_cmd)
sh <<'EOF'
# ok: heredoc-script-allexport-positional
sink "$key"
EOF
