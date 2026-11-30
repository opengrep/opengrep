<?php

function read_b($k, $r) {
  [$k => $y, 'b' => $x] = $r;
  return $x;
}

function other_key_tainted($k) {
  $r = [];
  $r['a'] = source();
  $r['b'] = 'fixed';
  // ok: computed-key-pattern-literal-key
  sink(read_b($k, $r));
}

function key_tainted($k) {
  $r = [];
  $r['a'] = 'fixed';
  $r['b'] = source();
  // ruleid: computed-key-pattern-literal-key
  sink(read_b($k, $r));
}
