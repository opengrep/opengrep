def computed_key_after_literal_key(k):
    d = {"a": "fixed", k: source()}
    # ruleid: test-dict-literal-computed-key
    sink(d["a"])


def literal_key_after_computed_key(k):
    d = {k: source(), "a": "fixed"}
    # ok: test-dict-literal-computed-key
    sink(d["a"])


K = "b"


def constant_key_after_literal_key():
    d = {"a": "fixed", K: source()}
    # ok: test-dict-literal-computed-key
    sink(d["a"])


def local_constant_key_after_literal_key():
    k = "b"
    d = {"a": "fixed", k: source()}
    # ok: test-dict-literal-computed-key
    sink(d["a"])


def computed_key_written_again(k):
    d = {k: source(), k: "fixed"}
    # ok: test-dict-literal-computed-key
    sink(d[k])


def computed_key_written_again_with_taint(k):
    d = {k: "fixed", k: source()}
    # ruleid: test-dict-literal-computed-key
    sink(d[k])
