# A case on a dict literal tests the value of each entry of its pattern.


def source():
    return "taint"


def sink(_x):
    pass


def entry_matches(p, x):
    match {"k": p}:
        case {"k": 1}:
            # ruleid: test-guard-literal-scrutinee
            sink(x)


def entry_does_not_match(p, x):
    match {"k": p}:
        case {"k": 1}:
            # ok: test-guard-literal-scrutinee
            sink(x)


def calls():
    entry_matches(1, source())
    entry_does_not_match(2, source())
