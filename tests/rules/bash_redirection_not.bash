# ok: bash_redirection_not
curl a > /dev/null
# ruleid: bash_redirection_not
curl b
# ruleid: bash_redirection_not
curl c > out
# ok: bash_redirection_not
x=$(curl d > /dev/null) | cat
