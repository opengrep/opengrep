FROM x
# MATCH:
RUN env --ignore-environment /bin/foo
RUN env -u X /bin/foo
ENV FOO=bar
