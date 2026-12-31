s=$(evil)
x=$(echo "$s" 2>/dev/null)
# ruleid: redirected-substitution
eval "$x"

y=$(echo safe 2>/dev/null)
# ok: redirected-substitution
eval "$y"

z=$(echo "$s" 2>&1 | cat)
# ruleid: redirected-substitution
eval "$z"
