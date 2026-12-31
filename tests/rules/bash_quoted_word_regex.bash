# ruleid: bash-quoted-word-regex
wget "https://example.com/a.tgz"
# ruleid: bash-quoted-word-regex
wget "https://example.com/\
b.tgz"
# ok: bash-quoted-word-regex
wget "ftp://example.com/c.tgz"
# ok: bash-quoted-word-regex
wget 'https://example.com/d.tgz'
