# MATCH:
cat <<'EOF'
sink 2
EOF
tac <<'EOF'
sink 2
EOF
# MATCH:
cat <<EOF
sink $X
EOF
