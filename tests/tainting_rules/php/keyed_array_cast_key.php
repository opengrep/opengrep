<?php

function integer_string_key_leaves_another_key() {
  $a = [2 => 'fixed', '1' => source()];
  // ok: test-keyed-array-cast-key
  sink($a[2]);
}

function boolean_key_leaves_another_key() {
  $a = [2 => 'fixed', true => source()];
  // ok: test-keyed-array-cast-key
  sink($a[2]);
}

function boolean_key_writes_the_integer_key() {
  $a = [1 => 'fixed', true => source()];
  // ruleid: test-keyed-array-cast-key
  sink($a[1]);
}

function null_key_writes_the_empty_string_key() {
  $a = ['' => 'fixed', null => source()];
  // ruleid: test-keyed-array-cast-key
  sink($a['']);
}

function float_key_writes_the_truncated_integer_key() {
  $a = [1 => 'fixed', 1.7 => source()];
  // ruleid: test-keyed-array-cast-key
  sink($a[1]);
}

function integer_string_index_reads_the_integer_key() {
  $a = [1 => source(), 2 => 'fixed'];
  // ruleid: test-keyed-array-cast-key
  sink($a['1']);
}

function integer_string_index_reads_a_clean_integer_key() {
  $a = [1 => source(), 2 => 'fixed'];
  // ok: test-keyed-array-cast-key
  sink($a['2']);
}
