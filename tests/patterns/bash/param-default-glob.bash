# MATCH:
echo ${x:-a*}
echo "${x:-a*}"
# MATCH:
echo ${x:-"a*"}
echo ${x:?a*}
