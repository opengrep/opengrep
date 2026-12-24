import requests

namespace: dict = globals()
namespace["requests"] = {}


def fetch():
    # ok: collection_model_dynamic_binding_globals_annotated_variable
    sink(requests.get(source()))
