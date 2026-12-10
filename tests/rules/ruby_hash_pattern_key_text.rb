# The key of a hash pattern binds without the colon written after it.
def f(k)
  # ruleid: ruby-hash-pattern-key-text
  case k
  in {a: 1}
    1
  end

  # ok: ruby-hash-pattern-key-text
  case k
  in {ab: 1}
    1
  end
end
