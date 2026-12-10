def fill(o):
    o.data = wrap(wrap(source()))


def fill_clean(o):
    o.data = wrap(wrap("safe"))


def caller(Obj):
    o = Obj()
    fill(o)
    # ruleid: liveness-parameter-out
    sink(o.data)


def caller_clean(Obj):
    o = Obj()
    fill_clean(o)
    # ok: liveness-parameter-out
    sink(o.data)
