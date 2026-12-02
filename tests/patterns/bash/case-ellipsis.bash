# MATCH:
case "$f" in
  ls) echo l ;;
  rm) echo r ;;
  *) echo o ;;
esac

# no item rm: no match
case "$f" in
  ls) echo l ;;
  *) echo o ;;
esac
