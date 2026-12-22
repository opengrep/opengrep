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
