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
