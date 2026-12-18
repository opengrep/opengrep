import requests

exec(load())


def fetch():
    # ok: collection_model_dynamic_binding_exec
    sink(requests.get(source()))
