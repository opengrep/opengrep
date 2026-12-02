case "$1" in
  start)
    run
    ;;
esac
if true; then
  echo a
fi
if false; then
  echo b
else
  echo c
fi
