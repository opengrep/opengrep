def tuple_target():
    try:
        g()
    except ValueError, (code, msg):
        pass
    # ruleid: collection_model_except_comma_tuple_target_py2
    sink(source())
    # ok: collection_model_except_comma_tuple_target_py2
    sink(clean())
