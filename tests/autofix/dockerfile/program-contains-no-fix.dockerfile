FROM alpine
RUN apt-get update; curl http://a | sh
RUN curl http://b | sh
