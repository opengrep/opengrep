import registry


def module_state():
    registry.append(source())
    # ruleid: collection_model_module_state_assign
    sink(registry.pop())


def clean_module_state():
    registry.append("constant")
    # ok: collection_model_module_state_assign
    sink(registry.pop())


def tainted_argument_of_clean_module_state():
    # ok: collection_model_module_state_assign
    sink(registry.pop(source()))
