def f():
    x = [[1], [2]]
    x[0][0] = source()
    x[1:2][0] = [3]
    # ruleid: test
    sink(x[0][0])
    y = [[1], [2]]
    y[1:][0] = source()
    # ok: test
    sink(y)
