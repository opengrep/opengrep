# A write that a callee makes to an imported variable is an effect of each
# function that calls it.
from config import settings


def fill(o):
    o.x = source()


def init():
    fill(settings)


def main():
    init()
    # ruleid: taint
    sink(settings.x)


def other():
    # ok: taint
    sink(settings.y)
