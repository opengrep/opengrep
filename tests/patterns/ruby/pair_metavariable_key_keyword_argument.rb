def g
  # MATCH:
  f(k: 1)
  # MATCH:
  f(:k => 1)
  # MATCH:
  f("k": 1)
  # MATCH:
  f("k" => 1)
  f(1)
end
