# A case on a hash literal tests the value of each entry of its pattern.

def entry_matches(p, x)
  case {k: p}
  in {k: 1}
    # ruleid: test-guard-literal-scrutinee-ruby
    sink(x)
  end
end

def entry_does_not_match(p, x)
  case {k: p}
  in {k: 1}
    # ok: test-guard-literal-scrutinee-ruby
    sink(x)
  end
end

def calls
  entry_matches(1, source())
  entry_does_not_match(2, source())
end
