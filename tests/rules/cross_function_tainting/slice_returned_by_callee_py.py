def tail(x):
    return x[1:]


def tainted_in_slice():
    # ruleid: slice-returned-by-callee
    sink(tail([1, source()]))


def tainted_before_slice():
    # ok: slice-returned-by-callee
    sink(tail([source(), 1]))
