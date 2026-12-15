#! /usr/bin/env bash
#
# List of tree-sitter parsers into a config file
# This runs from the project root and looks for tree-sitter parsers
# in the standard locations.
#
set -eu

# Paths are relative to the project root which can be
# semgrep, semgrep-proprietary, or semgrep-proprietary/OSS depending
# on context.
semgrep_paths=$(echo languages/*/tree-sitter/semgrep-*)
opengrep_paths=$(echo languages/*/tree-sitter/opengrep-*)

# Whether a dune file outside the grammar directory $2 depends on the
# library tree-sitter-lang.$1 of the grammar. The stubs of a grammar that
# no library uses are not linked.
is_used() {
  grep -rlw --include=dune "tree-sitter-lang\.$1" languages | grep -qv "^$2/"
}

# Extract 'some_lang' from folders named 'semgrep-some-lang' or 'opengrep-some-lang'
for path in $semgrep_paths; do
  dir=$(basename "$path")
  if is_used "${dir#semgrep-}" "$path"; then
    echo "${dir#semgrep-}" | tr '-' '_'
  fi
done
for path in $opengrep_paths; do
  dir=$(basename "$path")
  if is_used "${dir#opengrep-}" "$path"; then
    echo "${dir#opengrep-}" | tr '-' '_'
  fi
done
