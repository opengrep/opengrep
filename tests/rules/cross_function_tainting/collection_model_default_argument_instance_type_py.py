from collections import OrderedDict


class Settings:
    pass


def tainted_default_of_an_instance_of_a_class_of_the_file():
    d = Settings()
    # ok: collection_model_default_argument_instance_type
    sink(d.get("k", source()))


def tainted_default_of_an_ordered_dict_instance():
    d = OrderedDict()
    # ruleid: collection_model_default_argument_instance_type
    sink(d.get("k", source()))
