echo s1 > /tmp/out | cat
echo s2 2>/dev/null && true
x=$(echo s3 > /dev/null)
echo plain | cat
