# ruleid: heredoc-script-text
sh <<EOF
echo "$(source_cmd)"
echo safe
EOF
# ok: heredoc-script-text
sh <<'EOF'
echo safe
echo "$(source_cmd)"
EOF
