<?php

function key_of_tainted_value() {
  $a = ['id' => source(), 'title' => 'fixed'];
  // ruleid: test-keyed-array-literal
  sink($a['id']);
}

function key_of_clean_value() {
  $a = ['id' => source(), 'title' => 'fixed'];
  // ok: test-keyed-array-literal
  sink($a['title']);
}
