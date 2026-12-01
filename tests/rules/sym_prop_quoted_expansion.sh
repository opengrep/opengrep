host() {
  u="$host"
  # ruleid: sym-prop-quoted-expansion
  curl "$u"
}

other() {
  u="$port"
  # ok: sym-prop-quoted-expansion
  curl "$u"
}
