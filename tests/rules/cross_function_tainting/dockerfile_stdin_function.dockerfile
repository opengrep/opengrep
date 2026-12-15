FROM debian

# ruleid: dockerfile_stdin_function
RUN rm() { mysql db; }; source_cmd | rm -f /tmp/a
# ok: dockerfile_stdin_function
RUN source_cmd | rm -f /tmp/b
