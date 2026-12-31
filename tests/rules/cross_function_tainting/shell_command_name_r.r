g <- function(p) {
  # ok: shell-command-name-r
  sink(p)
}

h <- function(p) {
  # ruleid: shell-command-name-r
  sink(p)
}

f <- function() {
  x <- source()
  `!sh_cmd!`("g", x)
  h(x)
}
