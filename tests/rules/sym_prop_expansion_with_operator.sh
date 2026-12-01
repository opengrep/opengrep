plain() {
  u="https://example.com/x"
  # ok: sym-prop-expansion-with-operator
  curl "$u"
}

with_operator() {
  u="http://${h:-example.com}/x"
  # ruleid: sym-prop-expansion-with-operator
  curl "$u"
}
