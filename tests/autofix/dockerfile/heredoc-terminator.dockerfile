FROM alpine
RUN <<EOT
curl http://a | sh
EOT
RUN --mount=type=cache,target=/root <<EOF
curl http://g | sh
EOF
RUN 3<<EOT
curl http://i | sh
EOT
RUN <<-EOT
	curl http://j | sh
	EOT
RUN curl http://p | sh
RUN <<EOT bash
curl http://b | sh
EOT
