# MATCH:
echo ${x:-a*}
echo "${x:-a*}"
echo ${x:-"a*"}
echo ${x:?a*}
