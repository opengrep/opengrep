def f():
    x = [1, source()]
    # ruleid: test
    sink(x[1:])
    y = [source(), 1]
    # ok: test
    sink(y[1:])
