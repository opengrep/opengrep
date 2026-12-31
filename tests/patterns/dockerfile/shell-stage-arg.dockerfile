ARG BASE=tools
ARG VARIANT=prod
ARG TAG
ARG ALIAS=${BASE}
ARG QUOTED="tools"
ARG ESCAPED=to\ols
ARG UNKNOWN=${BASE%s}

FROM mcr.microsoft.com/powershell AS tools
SHELL ["pwsh", "-Command"]
RUN curl -s http://example.com/a | sh

FROM mcr.microsoft.com/powershell AS tools-prod
SHELL ["pwsh", "-Command"]
RUN curl -s http://example.com/b | sh

FROM ${BASE}
RUN curl -s http://example.com/c | sh

FROM tools-${VARIANT}
RUN curl -s http://example.com/d | sh

FROM tools:${VARIANT}
# MATCH:
RUN curl -s http://example.com/e | sh

FROM ${TAG}
# MATCH:
RUN curl -s http://example.com/f | sh

FROM ${ALIAS}
RUN curl -s http://example.com/g | sh

FROM ${QUOTED}
RUN curl -s http://example.com/h | sh

FROM ${ESCAPED}
RUN curl -s http://example.com/i | sh

FROM ${MISSING:-tools}
RUN curl -s http://example.com/j | sh

FROM "${BASE}"
RUN curl -s http://example.com/k | sh

FROM "tools"
RUN curl -s http://example.com/l | sh

ARG BASE=other
FROM ${BASE}
RUN curl -s http://example.com/m | sh

FROM ${BASE:+alpine}
# MATCH:
RUN curl -s http://example.com/n | sh

FROM ${MISSING:-${BASE}}
RUN curl -s http://example.com/o | sh

FROM ${MISSING:-"tools"}
RUN curl -s http://example.com/p | sh

FROM tools$$
RUN curl -s http://example.com/q | sh

FROM '${BASE}'
# MATCH:
RUN curl -s http://example.com/r | sh

FROM mcr.microsoft.com/powershell AS "quoted"
SHELL ["pwsh", "-Command"]
RUN curl -s http://example.com/s | sh

FROM quoted
# MATCH:
RUN curl -s http://example.com/t | sh

FROM ${TARGETARCH:-tools}
# MATCH:
RUN curl -s http://example.com/u | sh

FROM ${UNKNOWN+tools}
RUN curl -s http://example.com/v | sh
