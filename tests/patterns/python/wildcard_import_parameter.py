from a.b import *


def unbound():
    # ERROR:
    use(helper)


# The parameter shadows the wildcard import.
def shadowed(helper):
    use(helper)
