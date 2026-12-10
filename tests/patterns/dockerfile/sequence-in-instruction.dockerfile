FROM alpine
# MATCH:
RUN set -e; echo hi
RUN echo bye
RUN set -e
RUN echo after
