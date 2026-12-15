# ruleid: bash_redirection_inside
curl a > /dev/null
# ok: bash_redirection_inside
curl b
# ok: bash_redirection_inside
curl c > out
# ruleid: bash_redirection_inside
x=$(curl d > /dev/null) | cat
