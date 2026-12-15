def cases_do_not_fall_through(k):
    y = 0
    match k:
        case 1:
            y = taint_source()
        case _:
            # ok: taint-switch-case-python3
            sink(y)


def later_case_is_reachable(k):
    x = taint_source()
    match k:
        case 1:
            g(k)
        case _:
            # ruleid: taint-switch-case-python3
            sink(x)


# `case p1 | p2` matches if either alternative does.
def no_alternative_matches():
    match 3:
        case 1 | 2:
            # ok: taint-switch-case-python3
            sink(taint_source())


def an_alternative_matches():
    match 2:
        case 1 | 2:
            # ruleid: taint-switch-case-python3
            sink(taint_source())
