cat <<EOT | sh
hello
EOT
cat <<EOT && echo done
hello
EOT
cat <<EOT; echo x
hello
EOT
cat <<EOT | sh
other
EOT
