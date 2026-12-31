import requests


def render(context):
    locals().update(context)
    vars().update(context)
    return 0


def fetch():
    # ruleid: collection_model_dynamic_binding_locals_in_function
    sink(requests.get(source()))
    # ok: collection_model_dynamic_binding_locals_in_function
    sink(requests.get(clean()))
