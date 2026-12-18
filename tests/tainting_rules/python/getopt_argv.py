import getopt
import os
import sys


def f():
    options, operands = getopt.getopt(sys.argv[1:], "v")
    for name, value in options:
        # ruleid: test
        os.system(name)
        # ruleid: test
        os.system(value)
    # ruleid: test
    os.system(operands[0])
    # ok: test
    os.system("ls")
