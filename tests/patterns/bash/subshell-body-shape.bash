# MATCH:
x=$(curl a)
# MATCH:
(curl b)
# MATCH:
cat <(curl c)
{ curl d; }
