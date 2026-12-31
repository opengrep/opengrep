f() {
# MATCH:
	cat <<-EOF
		hello
	EOF
	cat <<EOF
		hello
EOF
}
