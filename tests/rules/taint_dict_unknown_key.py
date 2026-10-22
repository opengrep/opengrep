def spread_after_an_entry():
    d = {"a": 1, **taint_source()}
    # ruleid: taint-dict-unknown-key
    sink(d["a"])


def spread_before_an_entry():
    d = {**taint_source(), "a": 1}
    # ok: taint-dict-unknown-key
    sink(d["a"])


def dynamic_key_after_an_entry(k):
    d = {"a": 1, k: taint_source()}
    # ruleid: taint-dict-unknown-key
    sink(d["a"])


def dynamic_key_before_an_entry(k):
    d = {k: taint_source(), "a": 1}
    # ok: taint-dict-unknown-key
    sink(d["a"])


def two_dynamic_keys(k, j):
    d = {k: taint_source(), j: 1}
    # ruleid: taint-dict-unknown-key
    sink(d["x"])
