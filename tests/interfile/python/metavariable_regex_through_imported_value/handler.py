def run(cb, x):
    # ruleid: regex-on-bound-callee
    cb(x)


def run_other(cb, x):
    # ok: regex-on-bound-callee
    cb(x)
