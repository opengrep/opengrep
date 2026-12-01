def read_other_field(p):
    o = unknown(p)
    o.x = "safe"
    return o.y


def field_tainted(O):
    p = O()
    p.x = source()
    # ruleid: opaque-result-other-field-read
    sink(read_other_field(p))


def no_field_tainted(O):
    p = O()
    p.x = "safe"
    # ok: opaque-result-other-field-read
    sink(read_other_field(p))
