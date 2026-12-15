# MATCH:
echo a > f
# MATCH:
echo b > f | cat
# MATCH:
echo c > f && true
# MATCH:
false || echo d > f
# MATCH:
if true; then echo e > f; fi
# MATCH:
while true; do echo g > f; done
# MATCH:
fn() { echo h > f; }
# MATCH:
x=$(echo i > f)
# MATCH:
cat <(echo k > f)

echo j
echo l > g | cat
echo m | cat > f
