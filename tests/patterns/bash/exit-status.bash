f() {
  return 1
}
# MATCH:
exit 1
# MATCH:
exit "$rc"
echo exit 1
exit
