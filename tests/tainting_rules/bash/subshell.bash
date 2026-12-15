(y=$(source_cmd))
# ok: subshell
eval "$y"

z=$(w=$(source_cmd); echo ok)
# ok: subshell
eval "$w"

a=$(b=$(source_cmd); echo "$b")
# ruleid: subshell
eval "$a"

c=$(source_cmd)
(c=safe)
# ruleid: subshell
eval "$c"

# ruleid: subshell
(d=$(source_cmd); eval "$d")

cat <(f=$(source_cmd)) > /dev/null
# ok: subshell
eval "$f"

g=$(source_cmd)
h=$(echo "$g")
# ruleid: subshell
eval "$h"
