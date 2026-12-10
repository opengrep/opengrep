import helper


def tainted_url():
    # ruleid: module-function-in-helper
    sink(helper.fetch(source()))


def constant_url():
    # ok: module-function-in-helper
    sink(helper.fetch("constant"))
