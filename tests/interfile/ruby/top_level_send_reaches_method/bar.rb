class Bar
  def m(x)
    # ruleid: top-level-send-reaches-method
    sink(x)
  end

  def n(x)
    # ok: top-level-send-reaches-method
    sink(1)
  end
end
