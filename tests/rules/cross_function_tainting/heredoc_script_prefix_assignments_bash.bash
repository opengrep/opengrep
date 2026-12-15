S=$(source_cmd) sh <<'EOF'
# todoruleid: heredoc-script-prefix-assignments
sink "$S"
EOF
Q=$(source_cmd)
Q=1 sh <<'EOF'
# todook: heredoc-script-prefix-assignments
sink "$Q"
EOF
P=$(source_cmd)
P=$P sh <<'EOF'
# ruleid: heredoc-script-prefix-assignments
sink "$P"
EOF
O=$(source_cmd)
A=1 sh <<'EOF'
# ok: heredoc-script-prefix-assignments
sink "$O"
EOF
