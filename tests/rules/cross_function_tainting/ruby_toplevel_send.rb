class Bar
  def m(x)
    # ruleid: ruby-toplevel-send
    sink(x)
  end

  def n(x)
    # ok: ruby-toplevel-send
    sink(1)
  end
end

b = Bar.new
b.send(:m, source())
b.send(:n, source())
