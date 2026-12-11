from collections import OrderedDict


def tainted_default(d):
    # ruleid: collection_model_default_argument
    sink(d.get("k", source()))


def tainted_key_clean_default(d):
    # ok: collection_model_default_argument
    sink(d.get(source(), "x"))


def tainted_default_of_pop(d):
    # ruleid: collection_model_default_argument
    sink(d.pop("k", source()))


def tainted_key_clean_default_of_pop(d):
    # ok: collection_model_default_argument
    sink(d.pop(source(), "x"))


def tainted_default_of_setdefault(d):
    # ruleid: collection_model_default_argument
    sink(d.setdefault("k", source()))


def tainted_key_clean_default_of_setdefault(d):
    # ok: collection_model_default_argument
    sink(d.setdefault(source(), "x"))


def tainted_option_of_a_config_parser(cfg: configparser.ConfigParser):
    # ok: collection_model_default_argument
    sink(cfg.get("section", source()))


def tainted_default_of_a_dict(d: dict):
    # ruleid: collection_model_default_argument
    sink(d.get("k", source()))


def tainted_default_of_an_ordered_dict(d: collections.OrderedDict):
    # ruleid: collection_model_default_argument
    sink(d.get("k", source()))


def tainted_default_of_an_imported_ordered_dict(d: OrderedDict):
    # ruleid: collection_model_default_argument
    sink(d.get("k", source()))


def tainted_default_of_a_generic_dict(d: Dict[str, str]):
    # ruleid: collection_model_default_argument
    sink(d.get("k", source()))
