def apply_fn(fn, x):
    # ruleid: callback-alias-reaches-pattern
    fn(x)


def apply_fn_constant(fn):
    # ok: callback-alias-reaches-pattern
    fn("fixed")
