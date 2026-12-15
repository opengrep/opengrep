set -o pipefail -o allexport
key=$(source_cmd)
sh <<'EOF'
# ruleid: heredoc-script-allexport-long
sink "$key"
EOF
