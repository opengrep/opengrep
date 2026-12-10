def returns_tainted():
    x = wrap(wrap(source()))
    # ok: liveness-sink-at-exit
    return wrap(x)


def caller():
    # ruleid: liveness-sink-at-exit
    sink(returns_tainted())
