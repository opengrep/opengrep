# A spread writes the keys of its value: an entry written before it keeps its
# own value unless the spread value may have that key.
def spread_of_dict_with_other_key():
    d = {"secret": source()}
    x = {"safe": "ok", **d}
    # ok: taint
    sink(x["safe"])
    # ruleid: taint
    sink(x["secret"])


def spread_of_dict_with_unknown_key(k):
    d = {}
    d[k] = source()
    x = {"safe": "ok", **d}
    # ruleid: taint
    sink(x["safe"])
