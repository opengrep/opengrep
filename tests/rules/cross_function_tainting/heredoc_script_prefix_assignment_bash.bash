D=tmp true
echo "$D"
D=$(source_cmd)
read -p Q line
echo "$Q"
Q=$(source_cmd)
E=tmp
echo "$E"
E=$(source_cmd)
read -u 3 R
echo "$R"
R=$(source_cmd)
mapfile -u 3 M
echo "$M"
M=$(source_cmd)
sh <<'EOF'
# ruleid: heredoc-script-prefix-assignment
sink "$D"
# ruleid: heredoc-script-prefix-assignment
sink "$Q"
# ok: heredoc-script-prefix-assignment
sink "$E"
# ok: heredoc-script-prefix-assignment
sink "$R"
# ok: heredoc-script-prefix-assignment
sink "$M"
EOF
