# The 'from' and the 'to' of the propagator are in two statements, and the
# first one assigns no variable.
def two_statements(reader, buffer):
    reader.feed(request.data)
    reader.read_into(buffer)
    # ruleid: taint-propagator-from-in-earlier-node
    sink(buffer)


def clean_from(reader, buffer):
    reader.feed(request.label)
    reader.read_into(buffer)
    # ok: taint-propagator-from-in-earlier-node
    sink(buffer)


def other_destination(reader, buffer, other):
    reader.feed(request.data)
    reader.read_into(buffer)
    # ok: taint-propagator-from-in-earlier-node
    sink(other)


def in_loop(reader, buffer, items):
    reader.feed(request.data)
    for item in items:
        reader.read_into(buffer)
    # ruleid: taint-propagator-from-in-earlier-node
    sink(buffer)
