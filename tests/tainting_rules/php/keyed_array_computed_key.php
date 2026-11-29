<?php

function computed_key_may_equal_literal_key($k) {
  $a = ['k' => 'fixed', $k => source()];
  // ruleid: test-keyed-array-computed-key
  sink($a['k']);
}

function literal_keys_only() {
  $a = ['k' => 'fixed', 'j' => source()];
  // ok: test-keyed-array-computed-key
  sink($a['k']);
}
