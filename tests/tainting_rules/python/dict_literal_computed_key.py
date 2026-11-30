def computed_key_after_literal_key(k):
    d = {"a": "fixed", k: source()}
    # ruleid: test-dict-literal-computed-key
    sink(d["a"])


def literal_key_after_computed_key(k):
    d = {k: source(), "a": "fixed"}
    # ok: test-dict-literal-computed-key
    sink(d["a"])
