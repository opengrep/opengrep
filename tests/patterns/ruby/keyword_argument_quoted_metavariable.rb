def g
  # MATCH:
  f("k": 1)
  # MATCH:
  f(k: 1)
  # MATCH:
  f(:k => 1)
  f("k" => 1)
end
