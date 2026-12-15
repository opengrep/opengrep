a=$(export -f "$(source_cmd)")
# ok: declaration-output
sink "$a"
b=$(declare -f "$(source_cmd)")
# ruleid: declaration-output
sink "$b"
c=$(readonly -f "$(source_cmd)")
# ok: declaration-output
sink "$c"
d=$(declare +f "$(source_cmd)")
# ok: declaration-output
sink "$d"
e=$(export -p "$(source_cmd)")
# ok: declaration-output
sink "$e"
f() {
  g=$(local -p "$(source_cmd)")
  # ruleid: declaration-output
  sink "$g"
}
h=$(declare +p "$(source_cmd)")
# ruleid: declaration-output
sink "$h"
i=$(declare +F "$(source_cmd)")
# ok: declaration-output
sink "$i"
k() {
  l=$(local -f "$(source_cmd)")
  # ruleid: declaration-output
  sink "$l"
  m=$(local +p "$(source_cmd)")
  # ruleid: declaration-output
  sink "$m"
}
