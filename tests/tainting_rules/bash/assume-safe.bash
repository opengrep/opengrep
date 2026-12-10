x=$(source_cmd)
# ruleid: assume-safe
sink "$x"
# ruleid: assume-safe
sink $x
# ruleid: assume-safe
sink "a${x}b"
# ruleid: assume-safe
sink ${x:-y}
# ruleid: assume-safe
sink ${y:-$x}
# ruleid: assume-safe
sink ${x#a}
# ruleid: assume-safe
sink ${x//a/b}
# ruleid: assume-safe
sink "${x@Q}"
# the length of a tainted value, an operator, is tainted
# ruleid: assume-safe
sink ${#x}
# ok: assume-safe
sink ${w:-safe}
# a command, as echo, is a function that the option assumes safe
# ok: assume-safe
sink $(echo "$x")
# ok: assume-safe
sink "safe"
y=$(sanitize "$x")
# ok: assume-safe
sink "$y"
