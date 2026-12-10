import requests


def configure(values):
    globals().update(values)


def fetch():
    # ok: collection_model_dynamic_binding_globals
    sink(requests.get(source()))
