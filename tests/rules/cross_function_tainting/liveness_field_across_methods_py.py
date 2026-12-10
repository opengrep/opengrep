class Tainted:
    def __init__(self):
        self.value = wrap(wrap(source()))

    def run(self):
        # ruleid: liveness-field-across-methods
        sink(self.value)


class Clean:
    def __init__(self):
        self.value = wrap(wrap("safe"))

    def run(self):
        # ok: liveness-field-across-methods
        sink(self.value)
