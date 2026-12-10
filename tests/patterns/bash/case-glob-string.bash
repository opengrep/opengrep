# MATCH:
case $x in
  "a*") echo star ;;
esac

# MATCH:
case $x in
  a\*) echo star ;;
esac

# MATCH:
case $x in
  'a*') echo star ;;
esac

case $x in
  a*) echo star ;;
esac
