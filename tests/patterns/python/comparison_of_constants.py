def f(c):
    x = "a" if c else "b"
    y = "c" if c else "d"
    b = x == y
    foo(b)
    d = x < y
    foo(d)
    e = x in "abc"
    foo(e)
    g = x != "a"
    foo(g)
    # MATCH:
    foo(x)
