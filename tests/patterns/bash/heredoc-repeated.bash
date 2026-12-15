# MATCH:
cat <<A <<B
one
A
two
B
cat <<A
one
A
cat <<A <<B
one
A
three
B
