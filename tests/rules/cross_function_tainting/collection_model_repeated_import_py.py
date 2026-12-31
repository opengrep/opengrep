try:
    import simplejson as json
except ImportError:
    import json

import os
import os.path

try:
    import cPickle as pickle
except ImportError:
    from compat import pickle


def module_of_a_fallback_import():
    # ruleid: collection_model_repeated_import
    sink(json.get(source()))


def module_imported_with_its_submodule():
    # ruleid: collection_model_repeated_import
    sink(os.get(source()))


def name_that_a_from_import_also_binds():
    # ok: collection_model_repeated_import
    sink(pickle.get(source()))
