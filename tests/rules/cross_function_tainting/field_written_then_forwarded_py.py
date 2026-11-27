def read_through_unknown(p):
    v = unknown(p)
    return v.a


def write_then_forward(r):
    r.b = "fixed"
    return read_through_unknown(r)


def forwarded_field_tainted(O):
    d = O()
    d.a = source()
    # ruleid: field-written-then-forwarded
    sink(write_then_forward(d))


def nothing_tainted(O):
    d = O()
    d.a = "fixed"
    # ok: field-written-then-forwarded
    sink(write_then_forward(d))
