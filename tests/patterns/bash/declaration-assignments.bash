# The pattern is the builtin 'declare' with the flag '-r' and one
# assignment; the assignments of a declaration are matched by
# assignment-in-declaration.sgrep.

# MATCH:
declare -r a=b

readonly a=b

declare a=b c=d

declare a=b

f() {
  local a=b
}

a=b

a=b command

declare -r a=b c d
