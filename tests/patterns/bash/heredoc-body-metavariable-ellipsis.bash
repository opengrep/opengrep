# MATCH:
cat <<'EOF'
some text
EOF
# MATCH:
cat <<EOF
a $NAME b
EOF
cat < f
