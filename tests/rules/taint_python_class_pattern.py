def keyword_subpattern():
    p = source()
    match p:
        case Point(x=a):
            # ruleid: taint-python-class-pattern
            sink(a)


def positional_subpattern():
    p = source()
    match p:
        case Point(a):
            # ruleid: taint-python-class-pattern
            sink(a)


def clean_subject():
    p = "constant"
    match p:
        case Point(x=a):
            # ok: taint-python-class-pattern
            sink(a)


# The name of a keyword subpattern selects an attribute and binds nothing.
def keyword_is_not_a_binding(x):
    p = "constant"
    x = source()
    match p:
        case Point(x=a):
            # ruleid: taint-python-class-pattern
            sink(x)
            # ok: taint-python-class-pattern
            sink(a)


# A keyword subpattern reads its own attribute, not another one.
def keyword_subpattern_of_another_attribute(p):
    p.x = source()
    match p:
        case Point(y=b):
            # ok: taint-python-class-pattern
            sink(b)
        case Point(x=a):
            # ruleid: taint-python-class-pattern
            sink(a)


# A keyword subpattern is read from the subject, also after a positional one.
def keyword_after_a_positional_subpattern(p):
    p.k = source()
    match p:
        case Point(a, k=b):
            # ok: taint-python-class-pattern
            sink(a)
            # ruleid: taint-python-class-pattern
            sink(b)


# A positional subpattern is not read by index.
def positional_subpattern_of_an_indexed_value(p):
    p[0] = source()
    match p:
        case Point(a, b):
            # ok: taint-python-class-pattern
            sink(a)
