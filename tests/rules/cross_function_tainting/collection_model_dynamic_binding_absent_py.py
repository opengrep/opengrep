import requests


def exec(code):
    pass


exec(load())
print(globals()["requests"])


def fetch():
    # ruleid: collection_model_dynamic_binding_absent
    sink(requests.get(source()))
