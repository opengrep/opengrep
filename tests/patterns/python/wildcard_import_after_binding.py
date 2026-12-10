# The wildcard import is written after the binding of the module and rebinds
# the name.
request = None
from flask import *


def v():
    # MATCH:
    return request.args
