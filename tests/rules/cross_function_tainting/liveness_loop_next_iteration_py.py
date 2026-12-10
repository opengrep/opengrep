def read_next_iteration(items):
    y = ""
    for i in items:
        # ruleid: liveness-loop-next-iteration
        sink(wrap(y))
        y = wrap(wrap(source()))


def clean_next_iteration(items):
    y = ""
    for i in items:
        # ok: liveness-loop-next-iteration
        sink(wrap(y))
        y = wrap(wrap("safe"))
