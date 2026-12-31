r=$(source_cmd)
declare -nx r
sh <<'EOF'
# ruleid: heredoc-script-declare-nameref
sink "$r"
EOF
q=$(source_cmd)
declare -n q
sh <<'EOF'
# ok: heredoc-script-declare-nameref
sink "$q"
EOF
