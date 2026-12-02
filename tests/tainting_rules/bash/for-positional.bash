f() {
  for a; do
    # ruleid: for-positional
    eval "$a"
  done
}

g() {
  for b in x y; do
    # ok: for-positional
    eval "$b"
  done
}

h() {
  for c in "$@"; do
    # ruleid: for-positional
    eval "$c"
  done
}
