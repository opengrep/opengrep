def f(p):
    match p:
        case Point(x=1 | 2):
            a()
        case Point(1 | 2):
            b()
    # MATCH:
    return 1 | 2
