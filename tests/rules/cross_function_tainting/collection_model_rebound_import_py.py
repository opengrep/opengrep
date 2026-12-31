import queue
import json
import pickle as data

json = []
json.append(source())
# ruleid: collection_model_rebound_import
sink(json)


def local_list():
    queue = []
    queue.append(source())
    # ruleid: collection_model_rebound_import
    sink(queue.pop())


def local_of_an_aliased_import():
    data = []
    data.append(source())
    # ruleid: collection_model_rebound_import
    sink(data.pop())


def clean_local_list():
    queue = []
    queue.append("constant")
    # ok: collection_model_rebound_import
    sink(queue.pop())


class Holder:
    queue = {}
    # ok: collection_model_rebound_import
    sink(queue.get(source()))


def json():
    return {}


def function_with_the_identifier_of_an_import():
    # ok: collection_model_rebound_import
    sink(json.get(source()))


import heapq
import shelve


def read_of_a_starred_target():
    # ok: collection_model_rebound_import
    sink(heapq.pop(source()))


def read_of_a_capture(value):
    match value:
        case {"k": shelve}:
            # ok: collection_model_rebound_import
            sink(shelve.get(source()))


first, *heapq = [[], []]
