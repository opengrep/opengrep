set -o errexit
key=$(source_cmd)
sh <<'EOF'
# ok: heredoc-script-allexport-control
sink "$key"
EOF
