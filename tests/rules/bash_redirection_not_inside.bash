# ok: bash_redirection_not_inside
curl a > /dev/null
# ruleid: bash_redirection_not_inside
curl b
# ruleid: bash_redirection_not_inside
curl c > out
# ok: bash_redirection_not_inside
x=$(curl d > /dev/null) | cat
