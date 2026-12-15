from xlib import f


def run(x):
    # ruleid: alias-chain-call-reaches-pattern
    f(x)


def run_constant():
    # ok: alias-chain-call-reaches-pattern
    f("fixed")
