def wrap(p):
    return unknown(p)


def clean_eleven_fields_then_read(p):
    p.f0 = "fixed"
    p.f1 = "fixed"
    p.f2 = "fixed"
    p.f3 = "fixed"
    p.f4 = "fixed"
    p.f5 = "fixed"
    p.f6 = "fixed"
    p.f7 = "fixed"
    p.f8 = "fixed"
    p.f9 = "fixed"
    p.f10 = "fixed"
    v = wrap(p)
    return v.a


def field_tainted(O):
    o = O()
    o.a = source()
    # ruleid: many-fields-cleaned-then-forwarded
    sink(clean_eleven_fields_then_read(o))


def nothing_tainted(O):
    o = O()
    o.a = "safe"
    # ok: many-fields-cleaned-then-forwarded
    sink(clean_eleven_fields_then_read(o))
