FROM alpine
RUN <<EOT bash
curl http://b | sh
EOT
RUN <<A <<B
curl http://c | sh
A
curl http://d | sh
B
RUN python3 <<EOF
curl http://e | sh
EOF
RUN <<EOF
#!/usr/bin/env python3
curl http://f | sh
EOF
RUN cat <<EOT | bash
curl http://l | sh
EOT
COPY <<EOF /etc/x
curl http://h | sh
EOF
