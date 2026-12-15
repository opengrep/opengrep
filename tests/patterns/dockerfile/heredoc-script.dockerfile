FROM debian
RUN <<EOT
# MATCH:
curl http://z | sh
EOT
RUN <<EOT
#!/usr/bin/env python3
curl http://z | sh
EOT
RUN <<EOT
#!/bin/bash -e
# MATCH:
curl http://z | sh
EOT
RUN <<A <<B
curl http://z | sh
A
curl http://z | sh
B
RUN <<EOT bash
# MATCH:
curl http://z | sh
EOT
RUN <<EOT sh -eux
# MATCH:
curl http://z | sh
EOT
RUN <<EOT bash -c 'echo hi'
curl http://z | sh
EOT
RUN <<EOT bash script.sh
curl http://z | sh
EOT
RUN <<EOT python3
curl http://z | sh
EOT
RUN <<EOT cat
curl http://z | sh
EOT
RUN curl http://z -o z
