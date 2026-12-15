def splat_alone
  d = {**taint_source()}
  # ruleid: taint-dict-unknown-key-ruby
  sink(d)
end

def splat_after_an_entry
  d = {a: 1, **taint_source()}
  # ruleid: taint-dict-unknown-key-ruby
  sink(d[:a])
end

def splat_before_an_entry
  d = {**taint_source(), a: 1}
  # ok: taint-dict-unknown-key-ruby
  sink(d[:a])
end
