# A write that a callee makes to an instance variable is an effect of each
# method that calls it.
class A
  def set_x(v)
    @x = v
  end

  def init
    set_x(source)
  end

  def run
    init
    # ruleid: taint
    sink(@x)
  end

  def other
    # ok: taint
    sink(@y)
  end
end
