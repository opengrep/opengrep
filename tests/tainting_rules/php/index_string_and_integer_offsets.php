<?php

function string_offset_written_and_integer_offset_read($obj) {
  $obj['1'] = source();
  // ok: test-index-string-and-integer-offsets
  sink($obj[1]);
}

function string_offset_written_and_read($obj) {
  $obj['1'] = source();
  // ruleid: test-index-string-and-integer-offsets
  sink($obj['1']);
}
