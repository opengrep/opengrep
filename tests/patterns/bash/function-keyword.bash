# MATCH:
function f {
  rm -rf "$1"
}

# MATCH:
f() {
  rm -rf "$1"
}

# MATCH:
function g() {
  rm -rf "$1"
}
