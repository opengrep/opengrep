def f():
    x = source()
    y = x[1:]
    # ruleid: test
    sink(y)
    z = x[4:-17]
    # ruleid: test
    sink(z)
    w = x[::-1]
    # ruleid: test
    sink(w)
    # ruleid: test
    sink(x[1:])
    # ruleid: test
    sink(x[:])
    # ruleid: test
    sink(x[::])
    clean = "abc"
    # ok: test
    sink(clean[1:])
