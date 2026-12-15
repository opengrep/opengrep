# MATCH:
env A=1 sh <<'EOF'
sink 1
EOF
# MATCH:
env sh <<'EOF'
sink 2
EOF
env A=1 sh <<'EOF'
other 3
EOF
