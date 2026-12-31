import collections
import configparser
from typing import Dict, Optional, Union


class Settings:
    pass


def quoted_dictionary(d: "dict"):
    # ruleid: collection_model_default_argument_optional_class
    sink(d.get("key", source()))


def optional_qualified_dictionary(d: Optional[collections.OrderedDict]):
    # ruleid: collection_model_default_argument_optional_class
    sink(d.get("key", source()))


def union_with_parameterised_dictionary(d: Union[Dict[str, str], Settings]):
    # ruleid: collection_model_default_argument_optional_class
    sink(d.get("key", source()))


def optional_config(cfg: Optional[configparser.ConfigParser]):
    # ok: collection_model_default_argument_optional_class
    sink(cfg.get("section", source()))


def union_config(cfg: configparser.ConfigParser | None):
    # ok: collection_model_default_argument_optional_class
    sink(cfg.get("section", source()))


def optional_dictionary(d: Optional[dict]):
    # ruleid: collection_model_default_argument_optional_class
    sink(d.get("key", source()))


def union_dictionary(d: dict | None):
    # ruleid: collection_model_default_argument_optional_class
    sink(d.get("key", source()))
