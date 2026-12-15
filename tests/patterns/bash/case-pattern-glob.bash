# MATCH:
case $x in
  a*) echo star ;;
esac

case $x in
  "a*") echo star ;;
esac

case $x in
  /{a,b}) echo brace ;;
esac
