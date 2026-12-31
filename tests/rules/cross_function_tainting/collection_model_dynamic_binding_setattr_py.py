import sys
import requests

setattr(sys.modules[__name__], name(), {})


def fetch():
    # ok: collection_model_dynamic_binding_setattr
    sink(requests.get(source()))
