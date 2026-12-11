def f(v):
    # ERROR:
    match v:
        case {"a": 1, "b": 2}:
            pass

def g(v):
    match v:
        case {"b": 2}:
            pass
