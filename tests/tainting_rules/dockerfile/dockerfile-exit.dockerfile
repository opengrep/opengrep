FROM debian
ENV A=src
# ruleid: dockerfile-exit
RUN curl $A
RUN exit 1
# ruleid: dockerfile-exit
RUN curl $A
RUN B=$(src2)
# ok: dockerfile-exit
RUN curl $B
# ruleid: dockerfile-exit
RUN C=$(src2) && curl $C
