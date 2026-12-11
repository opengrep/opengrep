import requests

del globals()["requests"]


def fetch():
    # ok: collection_model_dynamic_binding_globals_delete
    sink(requests.get(source()))
