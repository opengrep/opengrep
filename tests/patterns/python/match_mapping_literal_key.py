def f(v):
    # ERROR:
    match v:
        case {1: x}:
            pass

def g(v):
    match v:
        case {2: y}:
            pass
