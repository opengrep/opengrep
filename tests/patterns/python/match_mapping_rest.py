def f(v):
    # ERROR:
    match v:
        case {"a": 1, **rest}:
            pass

def g(v):
    match v:
        case {"a": 1}:
            pass
