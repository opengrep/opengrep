<?php

function escaped_key_writes_the_same_key() {
  $a = ['a' => 'fixed', "\x61" => source()];
  // ruleid: test-keyed-array-escaped-key
  sink($a['a']);
}

function unescaped_keys_only() {
  $a = ['a' => 'fixed', 'b' => source()];
  // ok: test-keyed-array-escaped-key
  sink($a['a']);
}
