( ls() {
  # ok: stdin-function-subshell
  mysql db
} )
source_cmd | ls /tmp

x=$(rmdir() {
  # ok: stdin-function-subshell
  mysql db
})
source_cmd | rmdir /tmp/d

mkfifo() {
  # ruleid: stdin-function-subshell
  mysql db
}
( source_cmd | mkfifo /tmp/p )

() { source_cmd | ln -s /tmp/a /tmp/b; }
ln() {
  # ok: stdin-function-subshell
  mysql db
}

id() {
  # ruleid: stdin-function-subshell
  mysql db
}
() { source_cmd | id; }
