# The right operand of `or` runs when the left one is false, of `and` when it
# is true; its effects are guarded accordingly.


def source():
    return "taint"


def sink(_x):
    pass


def or_left_false(flag, x):
    # ruleid: test-guard-lazy-or
    r = flag or sink(x)
    return r


def or_left_true(flag, x):
    # ok: test-guard-lazy-or
    r = flag or sink(x)
    return r


def and_left_true(flag, x):
    # ruleid: test-guard-lazy-or
    r = flag and sink(x)
    return r


def and_left_false(flag, x):
    # ok: test-guard-lazy-or
    r = flag and sink(x)
    return r


def calls():
    or_left_false(False, source())
    or_left_true(True, source())
    and_left_true(True, source())
    and_left_false(False, source())
