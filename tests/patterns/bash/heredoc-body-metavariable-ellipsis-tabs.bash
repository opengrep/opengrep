# MATCH:
cat <<-EOF
	some text
	EOF
# MATCH:
cat <<-'EOF'
	lit
	EOF
cat < f
