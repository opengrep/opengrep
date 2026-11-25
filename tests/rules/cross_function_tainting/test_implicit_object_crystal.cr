# [.foo] in a [when] or [in] label is a call on the case value, or on its
# element in a tuple label; [&.foo] is a call on the block argument.

def case_value
  case source()
  # ruleid: test-implicit-object-crystal
  when .dangerous?
    a
  end
end

def case_value_clean
  case "constant"
  # ok: test-implicit-object-crystal
  when .dangerous?
    a
  end
end

def tuple_element
  case {source(), 1}
  # ruleid: test-implicit-object-crystal
  when {.dangerous?, _}
    a
  end
end

def tuple_element_clean
  case {"constant", source()}
  # ok: test-implicit-object-crystal
  when {.dangerous?, _}
    a
  end
end

def in_label
  case source()
  # ruleid: test-implicit-object-crystal
  in .dangerous?
    a
  end
end

def block_argument
  xs = [source()]
  # ruleid: test-implicit-object-crystal
  xs.each(&.dangerous?)
end

def block_argument_clean
  xs = ["constant"]
  # ok: test-implicit-object-crystal
  xs.each(&.dangerous?)
end
