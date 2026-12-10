# An alternative pattern matches the same alternatives, not a longer list.
# MATCH:
match s:
    case 1 | 2:
        f()

match s:
    case 1 | 2 | 5:
        f()
