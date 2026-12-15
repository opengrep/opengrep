FROM mcr.microsoft.com/powershell AS tools
SHELL ["pwsh", "-Command"]
RUN curl -s http://example.com/a | sh

FROM alpine
# MATCH:
RUN curl -s http://example.com/b | sh

FROM tools
RUN curl -s http://example.com/c | sh

FROM alpine:3.18 AS alpine
SHELL ["pwsh", "-Command"]
RUN curl -s http://example.com/d | sh

FROM alpine:3.19
# MATCH:
RUN curl -s http://example.com/e | sh

FROM tools@sha256:0000000000000000000000000000000000000000000000000000000000000000
# MATCH:
RUN curl -s http://example.com/f | sh
