import requests as http


def configure():
    global http
    http = []


def fetch():
    # ok: collection_model_dynamic_binding_global_assignment
    sink(http.get(source()))
