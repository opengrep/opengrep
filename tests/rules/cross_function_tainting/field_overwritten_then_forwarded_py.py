def read_through_unknown(p):
    v = unknown(p)
    return v.a


def overwrite_then_forward(r):
    r.a = "fixed"
    return read_through_unknown(r)


def forward(r):
    return read_through_unknown(r)


def overwritten_field_tainted(O):
    d = O()
    d.a = source()
    # ok: field-overwritten-then-forwarded
    sink(overwrite_then_forward(d))


def other_field_tainted(O):
    d = O()
    d.b = source()
    # ruleid: field-overwritten-then-forwarded
    sink(overwrite_then_forward(d))


def overwritten_and_other_field_tainted(O):
    d = O()
    d.a = source()
    d.b = source()
    # ruleid: field-overwritten-then-forwarded
    sink(overwrite_then_forward(d))


def field_tainted(O):
    d = O()
    d.a = source()
    # ruleid: field-overwritten-then-forwarded
    sink(forward(d))
