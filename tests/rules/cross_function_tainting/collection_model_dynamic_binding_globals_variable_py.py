import requests

namespace = globals()
namespace["requests"] = {}


def fetch():
    # ok: collection_model_dynamic_binding_globals_variable
    sink(requests.get(source()))
