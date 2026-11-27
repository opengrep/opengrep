def read_through_unknown(p):
    v = unknown(p)
    return v.a


def overwrite_then_forward(r):
    r.a = "fixed"
    return read_through_unknown(r)


def write_then_read(r):
    v = overwrite_then_forward(r)
    v.c = 1
    return v.a


def overwritten_field_tainted(O):
    d = O()
    d.a = source()
    # ok: opaque-result-field-written-then-read
    sink(write_then_read(d))


def other_field_tainted(O):
    d = O()
    d.b = source()
    # ruleid: opaque-result-field-written-then-read
    sink(write_then_read(d))


def no_field_tainted(O):
    d = O()
    d.a = "safe"
    # ok: opaque-result-field-written-then-read
    sink(write_then_read(d))
