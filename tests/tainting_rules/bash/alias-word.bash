alias a=($(source_cmd))
# ok: alias-word
sink "$a"

eval b=($(source_cmd))
# ruleid: alias-word
sink "$b"

c=($(source_cmd))
# ruleid: alias-word
sink "$c"
