import requests

exec(load(), {})


def fetch():
    # ruleid: collection_model_dynamic_binding_exec_new_dictionary
    sink(requests.get(source()))
