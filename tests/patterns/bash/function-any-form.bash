# MATCH:
function f {
  rm -rf "$1"
}

# MATCH:
f() {
  rm -rf "$1"
}

g() {
  echo "$1"
}
