# The 'from' of the propagator is the condition of a loop, and its 'to' is in
# the body of the loop.
def condition(acc):
    while request.data:
        acc.add(1)
    # ruleid: taint-propagator-from-in-condition
    sink(acc)


def clean_from(acc):
    while request.label:
        acc.add(1)
    # ok: taint-propagator-from-in-condition
    sink(acc)
