import requests
import json
import queue
import shelve
import heapq
import sqlite3
import socket
import zlib


def parameter_of_another_function(requests):
    pass


def module_function():
    # ruleid: collection_model_binding_of_another_function
    sink(requests.get(source()))


def value_pattern(v):
    match v:
        case json.Thing:
            pass


def module_function_of_a_value_pattern_qualifier():
    # ruleid: collection_model_binding_of_another_function
    sink(json.get(source()))


def enclosing():
    def nested():
        # ok: collection_model_binding_of_another_function
        sink(queue.get(source()))

    queue = {}
    nested()


def rebinds_the_module_name():
    global shelve
    shelve = {}


def reads_the_rebound_name():
    # ok: collection_model_binding_of_another_function
    sink(shelve.get(source()))


def rest_parameter(*heapq):
    # ok: collection_model_binding_of_another_function
    sink(heapq.get(source()))


def local_of_another_function():
    sqlite3 = []
    return sqlite3


def module_function_with_the_identifier_of_another_local():
    # ruleid: collection_model_binding_of_another_function
    sink(sqlite3.get(source()))


class Client:
    socket = None

    def method(self):
        # ruleid: collection_model_binding_of_another_function
        sink(socket.get(source()))


class Holder:
    zlib = None

    class Nested:
        # ruleid: collection_model_binding_of_another_function
        sink(zlib.get(source()))
