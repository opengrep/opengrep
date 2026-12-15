import os
from handler import run, run_other

f = os.system
g = os.getenv

run(f, source())
run_other(g, source())
