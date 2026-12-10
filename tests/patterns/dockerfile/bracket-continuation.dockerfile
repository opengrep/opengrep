FROM alpine

# MATCH:
RUN echo [a]

# A '[' opening a fragment after a continuation is never an array.
# MATCH:
RUN echo \
    [b]

# MATCH:
RUN \
    echo [c]

# MATCH:
RUN echo [d] \
    && echo [e]

# MATCH:
RUN [ -f /x ] \
    && echo [f]

# Brackets on both sides of the continuation, and a continuation inside a
# bracketed word. Docker removes the continuation, so '[g' and ']' form the
# single word '[g]'.
# MATCH:
RUN echo [g\
]
