# MATCH:
rm "$x"~/y
# MATCH:
rm "~/y"
# MATCH:
rm \~/y
rm ~/y
x=~/y
x=a:~/y
y="$x":~/y
