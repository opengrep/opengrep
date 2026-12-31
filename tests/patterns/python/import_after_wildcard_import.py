import json
from flask import *


def f(x):
    # ERROR:
    json.loads(x)
