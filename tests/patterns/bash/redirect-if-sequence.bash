# MATCH:
cd /tmp
if true; then rm x; fi 2>/dev/null

cd /var
if true; then rm x; fi 2>/dev/null
