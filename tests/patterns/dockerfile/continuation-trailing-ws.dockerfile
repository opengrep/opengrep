FROM alpine:3.19

# Trailing whitespace after backslash continuation (issue #629).
# The match must be reported at the RUN line.

# MATCH:
RUN echo hello \  
    world

# A line that ends with an escaped backslash does not continue, also with
# trailing whitespace: the next line is an instruction.
# MATCH:
RUN echo a \\
    RUN b

# MATCH:
RUN echo foo \\ 
    RUN bar
