<?php

function octal_key_overwrites_decimal_key() {
  $a = [8 => 'fixed', 010 => source()];
  // ruleid: test-keyed-array-octal-key
  sink($a[8]);
}

function octal_key_overwritten_by_decimal_key() {
  $a = [010 => source(), 8 => 'fixed'];
  // ok: test-keyed-array-octal-key
  sink($a[8]);
}
