import requests


def configure():
    requests = []

    def reset():
        nonlocal requests
        requests = []

    return reset


def fetch():
    # ruleid: collection_model_dynamic_binding_nonlocal
    sink(requests.get(source()))
