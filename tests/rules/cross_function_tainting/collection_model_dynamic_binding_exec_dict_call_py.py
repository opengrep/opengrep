import requests

exec(load(), dict())


def fetch():
    # ruleid: collection_model_dynamic_binding_exec_dict_call
    sink(requests.get(source()))
