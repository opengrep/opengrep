import requests

vars()["requests"] = {}


def fetch():
    # ok: collection_model_dynamic_binding_vars
    sink(requests.get(source()))
