import requests

namespaces = [locals() for _ in range(1)]


def fetch():
    # todoruleid: collection_model_dynamic_binding_locals_in_comprehension
    sink(requests.get(source()))
