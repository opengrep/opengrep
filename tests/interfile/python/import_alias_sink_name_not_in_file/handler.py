from xlib import f


def run(x):
    # ruleid: alias-call-reaches-pattern
    f(x)


def run_constant():
    # ok: alias-call-reaches-pattern
    f("fixed")
