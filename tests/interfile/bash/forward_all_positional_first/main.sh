third() {
  # ruleid: test-bash-forward-all-positional-first
  eval "$1"
}

prefix() {
  third "$@"
}

tainted_first() {
  prefix "$(get_input)" safe
}

other() {
  # ok: test-bash-forward-all-positional-first
  eval "$1"
}

forward() {
  other "$@"
}

tainted_second() {
  forward safe "$(get_input)"
}
