import requests


def configure(result=locals().update({"requests": {}})):
    pass


def fetch():
    # ok: collection_model_dynamic_binding_locals_default_value
    sink(requests.get(source()))
