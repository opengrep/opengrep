def read_through_unknown(p):
    return unknown(p)


def overwrite_then_forward(q):
    q.a = "fixed"
    return read_through_unknown(q)


def read_result_field(r):
    x = overwrite_then_forward(r)
    return x.a


def read_result_field_after_write(r):
    x = overwrite_then_forward(r)
    x.b = "z"
    return x.a


def overwritten_field_tainted(O):
    o = O()
    o.a.d = source()
    # ok: field-overwritten-then-read-by-caller
    sink(read_result_field(o))


def overwritten_field_tainted_after_write(O):
    o = O()
    o.a.d = source()
    # ok: field-overwritten-then-read-by-caller
    sink(read_result_field_after_write(o))


def other_field_tainted(O):
    o = O()
    o.e = source()
    # ruleid: field-overwritten-then-read-by-caller
    sink(read_result_field(o))
