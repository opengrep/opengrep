import requests

_, namespace = 0, globals()
namespace["requests"] = {}


def fetch():
    # ok: collection_model_dynamic_binding_globals_tuple_assignment
    sink(requests.get(source()))
