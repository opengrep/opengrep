source_cmd | touch /tmp/f

f1() {
  source_cmd | rm -f /tmp/f
}

f2() {
  # ok: stdin-function
  source_cmd | sudo rm -f /tmp/f
}

f3() {
  # ok: stdin-function
  source_cmd | chown root /tmp/f
}

f4() {
  source_cmd | chmod 644 /tmp/f
}

f5() {
  source_cmd | exit
}

f6() {
  x=$(cd /tmp)
  # ruleid: stdin-function
  sink "$x"
}

rm() {
  # ruleid: stdin-function
  mysql db
}

outer() {
  chmod() {
    # ruleid: stdin-function
    mysql db
  }
}

exit() {
  # ruleid: stdin-function
  mysql db
}

cd() {
  source_cmd
}

touch() {
  # ok: stdin-function
  mysql db
}

mkdir() {
  # ruleid: stdin-function
  mysql db
}

source_cmd | mkdir /tmp/d
