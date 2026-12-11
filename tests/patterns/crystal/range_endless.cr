# A range with no end is not the range to nil.
def f
  # MATCH:
  a = 1..
  b = 1..nil
end
