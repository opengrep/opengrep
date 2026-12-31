import requests
import httpx as client
import urllib.request
import http.client as connections


def module_function():
    # ruleid: collection_model_module_receiver
    sink(requests.get(source()))


def aliased_module_function():
    # ruleid: collection_model_module_receiver
    sink(client.get(source()))


def function_of_a_package():
    # ruleid: collection_model_module_receiver
    sink(urllib.get(source()))


def function_of_an_aliased_submodule():
    # ruleid: collection_model_module_receiver
    sink(connections.get(source()))


def module_function_of_a_constant():
    # ok: collection_model_module_receiver
    sink(requests.get("constant"))


def dictionary_read_at_tainted_key(d):
    # ok: collection_model_module_receiver
    sink(d.get(source()))


def read_of_a_field_at_tainted_key(o):
    # ok: collection_model_module_receiver
    sink(o.items.get(source()))
