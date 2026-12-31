secret=$(source_cmd)
# MATCH:
sh <<'EOF'
sink "$secret"
EOF
sh <<'EOF'
sink "$token"
EOF
