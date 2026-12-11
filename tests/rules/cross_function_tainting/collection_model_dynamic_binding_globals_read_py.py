import requests

value = globals().get("name")


def fetch():
    # ruleid: collection_model_dynamic_binding_globals_read
    sink(requests.get(source()))
