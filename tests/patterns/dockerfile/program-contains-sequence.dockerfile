FROM alpine
# MATCH:
RUN apt-get update; curl http://a | sh
# MATCH:
RUN curl http://b | sh
# MATCH:
RUN <<EOT
apt-get update
curl http://c | sh
echo done
EOT
RUN curl http://d -o f; sh f
RUN echo curl http://e | sh
