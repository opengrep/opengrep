# MATCH:
function f {
  rm -rf "$1"
}

f() {
  rm -rf "$1"
}

# MATCH:
function g() {
  rm -rf "$1"
}
