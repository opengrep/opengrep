FROM debian
# MATCH:
RUN cat <<EOF > /x
  hello
EOF
RUN cat /x
