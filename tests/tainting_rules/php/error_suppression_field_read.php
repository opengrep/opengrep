<?php

function other_field_tainted($r) {
  $r->a = source();
  $r->b = 'fixed';
  $y = @$r;
  // ok: test-error-suppression-field-read
  sink($y->b);
}

function field_tainted($r) {
  $r->a = source();
  $r->b = 'fixed';
  $y = @$r;
  // ruleid: test-error-suppression-field-read
  sink($y->a);
}
