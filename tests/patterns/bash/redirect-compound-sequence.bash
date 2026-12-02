# MATCH:
cd /tmp
while read -r l; do rm "$l"; done < list

# MATCH:
cd /tmp
while read -r l; do rm "$l"; done

cd /var
while read -r l; do rm "$l"; done < list
