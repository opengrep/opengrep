third() {
  # ruleid: test-bash-brace-word-positional
  eval "$3"
}

second() {
  # ok: test-bash-brace-word-positional
  eval "$2"
}

run() {
  third safe/{a,b} "$(get_input)"
  second safe/{a,b} "$(get_input)"
}
