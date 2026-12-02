read_line() {
  read -r line
  # ruleid: test-bash-function-reads-stdin
  eval "$line"
}

read_constant() {
  read -r line
  # ok: test-bash-function-reads-stdin
  eval "$line"
}

run() {
  printf '%s\n' "$(get_input)" | read_line
  printf '%s\n' constant | read_constant
}
