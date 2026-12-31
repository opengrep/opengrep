import requests


def handler():
    # ok: collection_model_except_target_before_handler
    sink(requests.get(source()))
    try:
        run()
    except ValueError as requests:
        pass


def module_receiver():
    # ruleid: collection_model_except_target_before_handler
    sink(requests.get(source()))
