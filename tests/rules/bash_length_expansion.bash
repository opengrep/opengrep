# ruleid: bash-length-expansion
echo ${x}

# ruleid: bash-length-expansion
echo ${x[1]}

# ok: bash-length-expansion
echo ${#x}

# ok: bash-length-expansion
echo ${#x[@]}
