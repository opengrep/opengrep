class E
  def E(x)
    # ok: ruby-method-with-class-name
    sink(x)
  end
end

class F
  def F(x)
    # ruleid: ruby-method-with-class-name
    sink(x)
  end
end

q = E.new(source())

def main
  w = E.new(source())
  f = F.new("a")
  f.F(source())
end
