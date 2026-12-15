# MATCH:
declare -F f

# MATCH:
if ! declare -F g >/dev/null; then :; fi

declare -F

declare -r a=b
