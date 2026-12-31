
FROM ubuntu:22.04

# RUN with a shell string that spans lines without continuations, followed
# by a heredoc COPY. docker build ends the RUN at its first line without a
# continuation and reads each line after it as an instruction of an unknown
# keyword, which it rejects. Opengrep reads the lines up to the COPY as a
# part of the RUN, with their newlines; the COPY and its heredoc are read.
RUN mkdir -p /var/www/html && \
    echo "<!DOCTYPE html>
<html>
<head><title>HTTP/TLS Lab</title></head>
<body>
    <h1>HTTP/TLS Lab</h1>
    <p>Month 7: HTTP/TLS &amp; Security</p>
    <script>console.log('JavaScript loaded');</script>
</body>
</html>" > /var/www/html/index.html

COPY <<'EOF' /workspace/scripts/capture.sh
#!/bin/bash

INTERFACE=${INTERFACE:-"eth0"}
OUTPUT=${OUTPUT:-"/workspace/captures/capture.pcap"}
FILTER=${FILTER:-""}

echo "Starting capture on $INTERFACE..."
if [ -n "$FILTER" ]; then
    tcpdump -i $INTERFACE -w $OUTPUT $FILTER
else
    tcpdump -i $INTERFACE -w $OUTPUT
fi

echo "Capture saved to $OUTPUT"
EOF
