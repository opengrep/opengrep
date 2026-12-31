x=1
# ok: stdin-wrapper-assignments
source_cmd | env A="$x" rm -f /tmp/f
# ruleid: stdin-wrapper-assignments
source_cmd | env A="$x" cat
# ok: stdin-wrapper-assignments
source_cmd | env "A"=$x rm -f /tmp/f
# ok: stdin-wrapper-assignments
source_cmd | env A=*.c rm -f /tmp/f
# ok: stdin-wrapper-assignments
source_cmd | sudo A="$x" rm -f /tmp/f
# ruleid: stdin-wrapper-assignments
source_cmd | sudo A="$x" cat
