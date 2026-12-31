import requests

count = len(globals())


def fetch():
    # todoruleid: collection_model_dynamic_binding_globals_inspected
    sink(requests.get(source()))
