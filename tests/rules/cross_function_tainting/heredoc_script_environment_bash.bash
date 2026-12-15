for ((i = N; i < 3; i++)); do :; done
(( M > 1 ))
echo $(( P + 1 ))
log() { echo "$LOGFILE"; }
for f in $A; do :; done
echo hi > "$B"
case $C in a) ;; esac
A=$(source_cmd)
N=$(source_cmd)
M=$(source_cmd)
P=$(source_cmd)
LOGFILE=$(source_cmd)
log
B=$(source_cmd)
C=$(source_cmd)
PATH=$(source_cmd):$PATH
dir=$(source_cmd)
sh <<'EOF'
# ruleid: heredoc-script-environment
sink "$PATH"
# ok: heredoc-script-environment
sink "$dir"
EOF
sh <<'EOF'
# ruleid: heredoc-script-environment
sink "$A"
# ruleid: heredoc-script-environment
sink "$B"
# ruleid: heredoc-script-environment
sink "$C"
EOF
sh <<'EOF'
# todoruleid: heredoc-script-environment
sink "$N"
# todoruleid: heredoc-script-environment
sink "$M"
# todoruleid: heredoc-script-environment
sink "$P"
# ok: heredoc-script-environment
sink "$LOGFILE"
EOF
