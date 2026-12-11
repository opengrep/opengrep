import json


def except_target_obscures_module():
    try:
        foo()
    except ValueError, json:
        # ok: collection_model_except_comma_py2
        sink(json.get(source()))


def module_receiver():
    # ruleid: collection_model_except_comma_py2
    sink(json.get(source()))
