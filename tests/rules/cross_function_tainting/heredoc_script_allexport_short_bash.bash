set -o errexit -a
key=$(source_cmd)
sh <<'EOF'
# ruleid: heredoc-script-allexport-short
sink "$key"
EOF
