# MATCH:
alias ll=ls
# MATCH:
alias ll='ls -l'
# MATCH:
alias la="ls -a" ll=ls
# MATCH:
alias a=(b c)
alias ll
ll=ls
echo ll=ls
