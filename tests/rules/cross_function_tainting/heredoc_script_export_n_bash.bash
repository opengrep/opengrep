A=$(source_cmd)
export -n A
sh <<'EOF'
# ok: heredoc-script-export-n
sink "$A"
EOF
