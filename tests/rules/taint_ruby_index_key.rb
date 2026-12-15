def hash_key(h)
  h[:password] = taint_source()
  # ok: taint-ruby-index-key
  sink(h[:other])
  # ruleid: taint-ruby-index-key
  sink(h[:password])
end

def array_index(a)
  a[0] = taint_source()
  # ok: taint-ruby-index-key
  sink(a[1])
  # ruleid: taint-ruby-index-key
  sink(a[0])
end

def key_not_known(h, k)
  h[k] = taint_source()
  # ruleid: taint-ruby-index-key
  sink(h[:a])
end
