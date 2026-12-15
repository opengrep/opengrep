f=$(evil)
# ruleid: redirection
echo a > "$f"

# ruleid: redirection
while read -r l; do :; done > "$f"

g=safe
# ok: redirection
echo a > "$g"
