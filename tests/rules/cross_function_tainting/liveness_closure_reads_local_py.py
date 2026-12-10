def read_in_closure():
    x = wrap(wrap(source()))
    # ruleid: liveness-closure-reads-local
    g = lambda: sink(wrap(x))
    run(g)


def clean_in_closure():
    x = wrap(wrap("safe"))
    # ok: liveness-closure-reads-local
    g = lambda: sink(wrap(x))
    run(g)
