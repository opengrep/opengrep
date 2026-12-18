def f(data):
    n = source()
    # ruleid: test
    sink(data[:n])
    m = 1
    # ok: test
    sink(data[:m])
