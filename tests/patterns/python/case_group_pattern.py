# A group pattern `(p)` matches what `p` matches.
# MATCH:
match s:
    case (1 | 2):
        f()

match s:
    case (1 | 3):
        f()
