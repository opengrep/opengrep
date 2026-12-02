# MATCH:
declare -r a=b

# MATCH:
readonly a=b

# MATCH:
declare a=b c=d

f() {
# MATCH:
  local a=b
}

# MATCH:
a=b

# An assignment that prefixes a command sets the environment of the
# command only.
a=b command

a=c
