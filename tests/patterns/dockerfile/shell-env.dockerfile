FROM alpine
SHELL ["/bin/env", "pwsh", "-Command"]
RUN curl -s http://example.com/a | sh

SHELL ["/bin/env", "bash", "-c"]
# MATCH:
RUN curl -s http://example.com/b | sh
