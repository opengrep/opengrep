def tainted_default(d):
    # ruleid: collection_model_default_argument_assign
    sink(d.get("k", source()))


def tainted_key(d):
    # ok: collection_model_default_argument_assign
    sink(d.get(source(), "x"))


def tainted_dictionary_clean_default():
    d = {"k": source()}
    # ruleid: collection_model_default_argument_assign
    sink(d.get("k", "x"))
