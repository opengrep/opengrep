# `callback` receives the taint of `source_a` from one recursive call and
# that of `source_b` from the other, never both in one call.

def walk(callback, node, value):
    callback(value)
    walk(callback, node.left, source_a())
    walk(callback, node.right, source_b())


def sinks(value):
    # ok: taint-callback-labels-in-recursion
    sink_ab(value)
    # ruleid: taint-callback-labels-in-recursion
    sink_a_not_b(value)
    # ruleid: taint-callback-labels-in-recursion
    sink_a(value)
    # ruleid: taint-callback-labels-in-recursion
    sink_b(value)


def main(node):
    walk(sinks, node, "x")
