def wrapped(o):
    return wrap(o)


def tainted(O):
    o = O()
    o.bad = source()
    # ruleid: opaque-result-returned-carries-fields
    sink(wrapped(o))


def clean_field(O):
    o = O()
    o.bad = "fixed"
    # ok: opaque-result-returned-carries-fields
    sink(wrapped(o))
