# ruleid: bash_redirection_and
curl a > /dev/null
# ok: bash_redirection_and
curl b
# ok: bash_redirection_and
curl c > out
# ruleid: bash_redirection_and
x=$(curl d > /dev/null) | cat
