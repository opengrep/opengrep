FROM alpine:3.19

# Issue #629: double backslash at end of continuation line.
# A line that ends with an escaped backslash does not continue, also with
# trailing whitespace: docker build reads the next line as an instruction,
# here of an unknown keyword, which it rejects.
RUN echo a \\
    world

# Same with trailing space after the double backslash
RUN echo hello \\ 
    world

RUN apt-get install -y \\
    curl
