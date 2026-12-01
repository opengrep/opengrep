<?php

function integer_string_key_writes_the_integer_key() {
  $a = [1 => 'fixed', '1' => source()];
  // ruleid: test-keyed-array-integer-string-key
  sink($a[1]);
}

function non_canonical_string_key_stays_a_string() {
  $a = [0 => 'fixed', '00' => source()];
  // ok: test-keyed-array-integer-string-key
  sink($a[0]);
}

function integer_string_key_beyond_the_native_range_writes_the_integer_key() {
  $a = [4611686018427387904 => 'fixed', '4611686018427387904' => source()];
  // ruleid: test-keyed-array-integer-string-key
  sink($a[4611686018427387904]);
}
