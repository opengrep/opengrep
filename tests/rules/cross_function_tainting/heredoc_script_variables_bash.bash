secret=$(source_cmd)

sh <<'EOF'
# ok: heredoc-script-variables
sink "$secret"
EOF

sh <<EOF
# ruleid: heredoc-script-variables
sink "$secret"
EOF

secret=$secret bash -s <<'EOF'
# ruleid: heredoc-script-variables
sink "$secret"
EOF

# ruleid: heredoc-script-variables
sink "$secret"
