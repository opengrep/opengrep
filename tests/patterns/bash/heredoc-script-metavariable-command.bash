# MATCH:
sh <<'EOF'
sink 1
EOF
# MATCH:
cat <<'EOF'
sink 2
EOF
sh <<'EOF'
other 3
EOF
