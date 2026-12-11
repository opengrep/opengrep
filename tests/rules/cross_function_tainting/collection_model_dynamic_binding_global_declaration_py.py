import requests as http


def configure():
    global http


def fetch():
    # ruleid: collection_model_dynamic_binding_global_declaration
    sink(http.get(source()))
