# MATCH:
x=$(for v in a b; do echo "$v"; done)
# MATCH:
y=$({ a | b; } 2>&1)
# MATCH:
z=$(if true; then echo a; fi)
w=1
