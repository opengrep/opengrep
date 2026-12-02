bash <<EOF
# MATCH:
curl http://a | sh
EOF
sh - <<'EOF'
# MATCH:
curl http://a | sh
EOF
bash -eo pipefail <<EOF
# MATCH:
curl http://a | sh
EOF
bash --rcfile f -s <<EOF
# MATCH:
curl http://a | sh
EOF
sudo bash <<EOF
# MATCH:
curl http://a | sh
EOF
cat <<EOF
curl http://a | sh
EOF
bash -c 'echo hi' <<EOF
curl http://a | sh
EOF
bash script.sh <<EOF
curl http://a | sh
EOF
bash <<EOF < file
curl http://a | sh
EOF
