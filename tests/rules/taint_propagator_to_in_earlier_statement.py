# The 'to' of the propagator is in a statement before its 'from', and that
# statement assigns no variable.
def two_statements(writer, buffer):
    writer.attach(buffer)
    writer.write(request.data)
    # ruleid: taint-propagator-to-in-earlier-statement
    sink(buffer)


def clean_from(writer, buffer):
    writer.attach(buffer)
    writer.write(request.label)
    # ok: taint-propagator-to-in-earlier-statement
    sink(buffer)


def to_before_if(writer, buffer, cond):
    writer.attach(buffer)
    if cond:
        writer.write(request.data)
    # ruleid: taint-propagator-to-in-earlier-statement
    sink(buffer)


# The head of the loop is a join, which drops the pending 'to'.
def to_before_loop(writer, buffer, items):
    writer.attach(buffer)
    for item in items:
        writer.write(request.data)
    # todoruleid: taint-propagator-to-in-earlier-statement
    sink(buffer)


# An assignment to the 'to' does not cancel the propagation.
def to_reassigned(writer, buffer):
    writer.attach(buffer)
    buffer = "clean"
    writer.write(request.data)
    # ruleid: taint-propagator-to-in-earlier-statement
    sink(buffer)
