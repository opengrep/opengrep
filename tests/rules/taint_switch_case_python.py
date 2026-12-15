def later_mapping_case_is_reachable(m):
    x = taint_source()
    match m:
        case {"a": a}:
            g(a)
        case {"b": _}:
            # ruleid: taint-switch-case-python
            sink(x)


def cases_do_not_fall_through(k):
    y = 0
    match k:
        case 1:
            y = taint_source()
        case _:
            # ok: taint-switch-case-python
            sink(y)


def break_leaves_the_loop(ks):
    y = 0
    for k in ks:
        match k:
            case 1:
                y = taint_source()
                break
            case _:
                pass
        y = 0
    # ruleid: taint-switch-case-python
    sink(y)


def break_skips_the_rest_of_the_loop(ks):
    for k in ks:
        y = 0
        match k:
            case 1:
                y = taint_source()
                break
            case _:
                pass
        # ok: taint-switch-case-python
        sink(y)


def mapping_rest_binds_the_map():
    v = {"a": 1, "b": taint_source()}
    match v:
        case {"a": 1, **rest}:
            # ruleid: taint-switch-case-python
            sink(rest)


def mapping_rest_of_an_untainted_map():
    v = {"a": 1, "b": 2}
    match v:
        case {"a": 1, **rest}:
            # ok: taint-switch-case-python
            sink(rest)


def mapping_literal_key():
    v = {1: taint_source()}
    match v:
        case {1: x}:
            # ruleid: taint-switch-case-python
            sink(x)


def mapping_value_key():
    v = {Color.RED: taint_source()}
    match v:
        case {Color.RED: y}:
            # ruleid: taint-switch-case-python
            sink(y)


def mapping_other_key():
    v = {"k": taint_source(), "j": 1}
    match v:
        case {"j": w}:
            # ok: taint-switch-case-python
            sink(w)


def mapping_rest_excludes_a_matched_key(v):
    v["a"] = taint_source()
    match v:
        case {"a": x, **rest}:
            # ruleid: taint-switch-case-python
            sink(x)
            # ok: taint-switch-case-python
            sink(rest)


def mapping_rest_keeps_the_other_keys(v):
    v["b"] = taint_source()
    match v:
        case {"a": x, **rest}:
            # ok: taint-switch-case-python
            sink(x)
            # ruleid: taint-switch-case-python
            sink(rest)


def mapping_key_of_a_map_built_by_writes(v):
    v["k"] = taint_source()
    match v:
        case {"j": w}:
            # ok: taint-switch-case-python
            sink(w)
        case {"k": z}:
            # ruleid: taint-switch-case-python
            sink(z)
