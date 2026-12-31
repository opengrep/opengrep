import requests

exec(load(), namespace)


def fetch():
    # ok: collection_model_dynamic_binding_exec_namespace
    sink(requests.get(source()))
