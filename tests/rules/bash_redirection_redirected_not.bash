# ruleid: bash_redirection_redirected_not
curl a > /dev/null
# ok: bash_redirection_redirected_not
curl b
# ok: bash_redirection_redirected_not
curl c > out
# ruleid: bash_redirection_redirected_not
x=$(curl d > /dev/null) | cat
