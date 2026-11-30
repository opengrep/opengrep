<?php

function destructure_tainted_key() {
  $r = ['a' => 'fixed', 'b' => source()];
  ['b' => $x] = $r;
  // ruleid: test-keyed-array-destructuring-of-variable
  sink($x);
}

function destructure_clean_key() {
  $r = ['a' => 'fixed', 'b' => source()];
  ['a' => $x] = $r;
  // ok: test-keyed-array-destructuring-of-variable
  sink($x);
}

function computed_key_pattern_reads_a_written_literal_key($k) {
  $r = [];
  $r['a'] = 'fixed';
  $r['b'] = source();
  [$k => $y, 'b' => $x] = $r;
  // ruleid: test-keyed-array-destructuring-of-variable
  sink($x);
}

function computed_key_pattern_reads_a_literal_key_written_first($k) {
  $r = [];
  $r['b'] = source();
  $r['a'] = 'fixed';
  [$k => $y, 'b' => $x] = $r;
  // ruleid: test-keyed-array-destructuring-of-variable
  sink($x);
}

function computed_key_pattern_reads_a_clean_written_literal_key($k) {
  $r = [];
  $r['a'] = source();
  $r['b'] = 'fixed';
  [$k => $y, 'b' => $x] = $r;
  // ok: test-keyed-array-destructuring-of-variable
  sink($x);
}
