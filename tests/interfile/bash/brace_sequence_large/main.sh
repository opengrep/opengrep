after_sequence() {
  shift 9
  # ruleid: test-bash-brace-sequence-large
  eval "$1"
}

within_sequence() {
  # ok: test-bash-brace-sequence-large
  eval "$2"
}

all_parameters() {
  # ruleid: test-bash-brace-sequence-large
  eval "$@"
}

run() {
  after_sequence {1..100000000} "$(get_input)"
  within_sequence {1..100000000} "$(get_input)"
  all_parameters {1..100000000} "$(get_input)"
}
