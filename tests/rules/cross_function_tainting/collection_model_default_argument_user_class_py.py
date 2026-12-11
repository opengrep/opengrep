class dict:
    pass


def tainted_default_of_a_class_of_the_file(d: dict):
    # ok: collection_model_default_argument_user_class
    sink(d.get("k", source()))
