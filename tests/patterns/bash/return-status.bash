f() {
  # MATCH:
  return 1
}
for i in 1; do
  # MATCH:
  break 1
  # MATCH:
  continue 1
done
# MATCH:
exit 1
exit
return 2
