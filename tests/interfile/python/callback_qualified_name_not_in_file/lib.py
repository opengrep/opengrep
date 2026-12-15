def apply_fn(fn, x):
    # ruleid: callback-resolved-call-reaches-pattern
    fn(x)


def apply_fn_constant(fn):
    # ok: callback-resolved-call-reaches-pattern
    fn("fixed")
