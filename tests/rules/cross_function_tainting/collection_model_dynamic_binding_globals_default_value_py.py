import requests


def install(namespace=globals()):
    namespace["requests"] = {}


def fetch():
    # ok: collection_model_dynamic_binding_globals_default_value
    sink(requests.get(source()))
