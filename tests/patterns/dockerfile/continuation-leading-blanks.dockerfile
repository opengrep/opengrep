FROM alpine

# BuildKit keeps the leading blanks of a continuation line.
# MATCH:
RUN echo ab\
    cd

# MATCH:
RUN echo ab\
	cd

# A comment line inside a continuation is removed.
# MATCH:
RUN echo ab\
# comment
    cd

# An empty line inside a continuation is removed.
# MATCH:
RUN echo ab\

    cd

# Without a blank, the two lines form the word abcd.
RUN echo ab\
cd
