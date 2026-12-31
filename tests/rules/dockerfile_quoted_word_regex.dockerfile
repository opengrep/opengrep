FROM alpine
# ruleid: dockerfile-quoted-word-regex
RUN wget -q "https://example.com/a.tgz"
# ok: dockerfile-quoted-word-regex
RUN wget -q "ftp://example.com/c.tgz"
# ok: dockerfile-quoted-word-regex
RUN wget -q 'https://example.com/d.tgz'
