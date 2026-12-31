import requests

locals()["requests"] = {}


def fetch():
    # ok: collection_model_dynamic_binding_locals
    sink(requests.get(source()))
