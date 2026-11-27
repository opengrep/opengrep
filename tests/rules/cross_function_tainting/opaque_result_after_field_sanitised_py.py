def sanitised_then_wrapped(o):
    o.x = clean(o.x)
    return wrap(o).x


def wrapped(o):
    return wrap(o).x


def sanitised_field_tainted(O):
    o = O()
    o.x = source()
    # ok: opaque-result-after-field-sanitised
    sink(sanitised_then_wrapped(o))


def field_tainted_without_sanitiser(O):
    o = O()
    o.x = source()
    # ruleid: opaque-result-after-field-sanitised
    sink(wrapped(o))


def other_field_tainted(O):
    o = O()
    o.y = source()
    # ruleid: opaque-result-after-field-sanitised
    sink(sanitised_then_wrapped(o))


def no_field_tainted(O):
    o = O()
    o.x = "safe"
    # ok: opaque-result-after-field-sanitised
    sink(sanitised_then_wrapped(o))
