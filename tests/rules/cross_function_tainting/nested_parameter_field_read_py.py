def read_nested(o):
    o.c = "fixed"
    return o.a.b


def nested_field_tainted(O):
    o = O()
    o.a.b = source()
    # ruleid: nested-parameter-field-read
    sink(read_nested(o))


def sibling_field_tainted(O):
    o = O()
    o.a.d = source()
    # ok: nested-parameter-field-read
    sink(read_nested(o))
