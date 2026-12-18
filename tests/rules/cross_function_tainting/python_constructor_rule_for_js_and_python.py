class Used:
    def __init__(self, x):
        # ruleid: python-constructor-rule-for-js-and-python
        sink(x)


class Unused:
    def __init__(self, x):
        # ok: python-constructor-rule-for-js-and-python
        sink("a")


def run():
    q = Used(source())
    r = Unused(source())
