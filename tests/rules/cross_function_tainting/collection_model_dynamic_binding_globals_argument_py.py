import requests


def install(namespace):
    namespace["requests"] = {}


install(globals())


def fetch():
    # ok: collection_model_dynamic_binding_globals_argument
    sink(requests.get(source()))
