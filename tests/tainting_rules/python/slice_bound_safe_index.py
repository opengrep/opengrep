def f(data):
    n = source()
    # ok: test
    sink(data[:n])
    x = source()
    # ruleid: test
    sink(x[:n])
