FROM alpine
# MATCH:
RUN <<EOT bash -x
set -e
echo hi
EOT
# MATCH:
RUN <<EOT bash -eo pipefail
echo hi
EOT
RUN <<EOT sh
echo hi
EOT
# MATCH:
RUN <<EOT
bash
EOT
