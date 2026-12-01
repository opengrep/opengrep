def read_after_clean(p):
    p.x = "safe"
    o = unknown(p)
    return o.y


def other_field_tainted(O):
    q = O()
    q.z = source()
    # ruleid: argument-field-cleaned-before-unknown-call
    sink(read_after_clean(q))


def cleaned_field_tainted(O):
    q = O()
    q.x = source()
    # ok: argument-field-cleaned-before-unknown-call
    sink(read_after_clean(q))
