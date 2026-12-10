G = wrap(wrap(source()))
H = wrap(wrap("safe"))


def read_tainted():
    # ruleid: liveness-module-global
    sink(G)


def read_clean():
    # ok: liveness-module-global
    sink(H)
