def f(n)
  # MATCH:
  a = 1..n
  b = 1...n
  # MATCH:
  c = (1..)
  # MATCH:
  d = (..n)
end
