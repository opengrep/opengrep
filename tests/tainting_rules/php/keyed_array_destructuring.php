<?php

function destructured_key_of_tainted_value() {
  ['a' => $x, 'b' => $y] = ['a' => source(), 'b' => 'fixed'];
  // ruleid: test-keyed-array-destructuring
  sink($x);
}

function destructured_key_of_clean_value() {
  ['a' => $x, 'b' => $y] = ['a' => source(), 'b' => 'fixed'];
  // ok: test-keyed-array-destructuring
  sink($y);
}

function list_destructured_key_of_tainted_value() {
  list('a' => $x, 'b' => $y) = ['a' => source(), 'b' => 'fixed'];
  // ruleid: test-keyed-array-destructuring
  sink($x);
}

function list_destructured_key_of_clean_value() {
  list('a' => $x, 'b' => $y) = ['a' => source(), 'b' => 'fixed'];
  // ok: test-keyed-array-destructuring
  sink($y);
}

function keyed_pattern_inside_positional_destructuring() {
  [['a' => $x, 'b' => $y]] = [['a' => 'fixed', 'b' => source()]];
  // ok: test-keyed-array-destructuring
  sink($x);
}

function keyed_pattern_inside_positional_destructuring_tainted() {
  [['a' => $x, 'b' => $y]] = [['a' => 'fixed', 'b' => source()]];
  // ruleid: test-keyed-array-destructuring
  sink($y);
}

function positional_destructuring_of_missing_index() {
  [$x, ['k' => $y]] = [5 => 'fixed', 6 => ['k' => source()]];
  // ok: test-keyed-array-destructuring
  sink($y);
}

function keyed_destructuring_of_missing_key() {
  ['a' => $x, 'z' => $y] = ['a' => 'fixed', 'b' => source()];
  // ok: test-keyed-array-destructuring
  sink($y);
}

function computed_outer_key_with_a_keyed_pattern_inside($k) {
  [$k => $x, 'bar' => ['k' => $y]] = [$k => source(), 'bar' => ['k' => 'fixed']];
  // ok: test-keyed-array-destructuring
  sink($y);
}

function computed_outer_key_with_a_tainted_keyed_pattern_inside($k) {
  [$k => $x, 'bar' => ['k' => $y]] = [$k => 'fixed', 'bar' => ['k' => source()]];
  // ruleid: test-keyed-array-destructuring
  sink($y);
}

function computed_key_pattern_reads_a_record_at_the_literal_key($k) {
  $rhs = ['foo' => source(), 'bar' => 'fixed'];
  [$k => $a, 'foo' => $x] = $rhs;
  // ruleid: test-keyed-array-destructuring
  sink($x);
}

function computed_key_pattern_reads_a_record_at_the_clean_literal_key($k) {
  $rhs = ['foo' => 'fixed', 'bar' => source()];
  [$k => $a, 'foo' => $x] = $rhs;
  // ok: test-keyed-array-destructuring
  sink($x);
}

function computed_key_pattern_on_pairs_held_in_a_variable($k) {
  $rhs = [$k => source(), 'foo' => 'fixed'];
  [$k => $a, 'foo' => $x] = $rhs;
  // ok: test-keyed-array-destructuring
  sink($x);
}

function computed_key_pattern_on_pairs_in_another_order($k) {
  [$k => $a, 'foo' => $x] = ['foo' => source(), $k => 'fixed'];
  // ruleid: test-keyed-array-destructuring
  sink($x);
}

function computed_key_pattern_inside_a_keyed_pattern($j) {
  ['a' => [$j => $b, 'foo' => $x]] = ['a' => [$j => 'fixed', 'foo' => source()]];
  // ruleid: test-keyed-array-destructuring
  sink($x);
}

function computed_key_pattern_inside_a_keyed_pattern_clean($j) {
  ['a' => [$j => $b, 'foo' => $x]] = ['a' => [$j => source(), 'foo' => 'fixed']];
  // ok: test-keyed-array-destructuring
  sink($x);
}

function computed_key_pattern_inside_a_computed_key_pattern($k, $j) {
  [$k => [$j => $b, 'foo' => $x], 'bar' => $c] = [$k => [$j => 'fixed', 'foo' => source()], 'bar' => 'fixed'];
  // ruleid: test-keyed-array-destructuring
  sink($x);
}

function computed_key_pattern_inside_a_computed_key_pattern_clean($k, $j) {
  [$k => [$j => $b, 'foo' => $x], 'bar' => $c] = [$k => [$j => source(), 'foo' => 'fixed'], 'bar' => 'fixed'];
  // ok: test-keyed-array-destructuring
  sink($x);
}

function computed_key_pattern_on_nested_pairs_held_in_a_variable($k, $j) {
  $rhs = [$k => [$j => 'fixed', 'foo' => source()]];
  [$k => [$j => $a, 'foo' => $x]] = $rhs;
  // ruleid: test-keyed-array-destructuring
  sink($x);
}

function computed_key_pattern_on_nested_pairs_held_in_a_variable_clean($k, $j) {
  $rhs = [$k => [$j => source(), 'foo' => 'fixed']];
  [$k => [$j => $a, 'foo' => $x]] = $rhs;
  // ok: test-keyed-array-destructuring
  sink($x);
}
