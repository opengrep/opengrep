fourth() {
  # ruleid: test-bash-brace-sequence-positional
  eval "$4"
}

third() {
  # ok: test-bash-brace-sequence-positional
  eval "$3"
}

run() {
  fourth {1..3} "$(get_input)"
  third {1..3} "$(get_input)"
}
