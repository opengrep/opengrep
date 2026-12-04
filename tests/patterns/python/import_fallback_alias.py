try:
    import cPickle as pickle
except ImportError:
    import pickle


def load(data):
    # ERROR:
    return pickle.loads(data)
