# MATCH:
case $x in
  "/{a,b}") echo brace ;;
esac

# MATCH:
case $x in
  /{a,b}) echo brace ;;
esac

case $x in
  /a) echo brace ;;
esac
