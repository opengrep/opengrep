def tainted_default(d):
    # ruleid: collection_model_default_argument
    sink(d.get("k", source()))


def tainted_key_clean_default(d):
    # ok: collection_model_default_argument
    sink(d.get(source(), "x"))


def tainted_default_of_pop(d):
    # ruleid: collection_model_default_argument
    sink(d.pop("k", source()))


def tainted_key_clean_default_of_pop(d):
    # ok: collection_model_default_argument
    sink(d.pop(source(), "x"))


def tainted_default_of_setdefault(d):
    # ruleid: collection_model_default_argument
    sink(d.setdefault("k", source()))


def tainted_key_clean_default_of_setdefault(d):
    # ok: collection_model_default_argument
    sink(d.setdefault(source(), "x"))
