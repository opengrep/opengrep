X=a
Y=a
bash <<'OUT'
export X=$(source_cmd)
Y=$(source_cmd)
sh <<'IN'
# ruleid: heredoc-script-nested
sink "$X"
# ok: heredoc-script-nested
sink "$Y"
IN
OUT
Z=$(source_cmd)
bash <<'OUT'
sh <<'IN'
# todook: heredoc-script-nested
sink "$Z"
IN
OUT
