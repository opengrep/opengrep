case $v in
  a*) echo glob ;;
esac
[[ $v == a* ]]
[[ $v =~ a* ]]
rm ~a*
# MATCH:
echo "a*"
# MATCH:
[[ $v == "a*" ]]
case $v in
  # MATCH:
  "a*") echo str ;;
esac
