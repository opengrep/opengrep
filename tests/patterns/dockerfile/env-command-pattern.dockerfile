FROM x
# MATCH:
RUN env -i /bin/foo
RUN env /bin/foo
ENV i x
