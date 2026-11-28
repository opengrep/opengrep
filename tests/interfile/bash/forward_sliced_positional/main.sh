first() {
  # ruleid: test-bash-forward-sliced-positional
  eval "$1"
}

drop_first() {
  first "${@:2}"
}

tainted_second() {
  drop_first safe "$(get_input)"
}

constant() {
  # ok: test-bash-forward-sliced-positional
  eval "fixed"
}

drop_first_constant() {
  constant "${@:2}"
}

tainted_second_constant() {
  drop_first_constant safe "$(get_input)"
}
