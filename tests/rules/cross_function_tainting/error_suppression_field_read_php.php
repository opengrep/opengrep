<?php

function read_name($r) {
  $u = @$r->user;
  return $u->name;
}

function other_field_tainted() {
  $r = new Req();
  $r->user->email = source();
  // ok: error-suppression-field-read
  sink(read_name($r));
}

function field_tainted() {
  $r = new Req();
  $r->user->name = source();
  // ruleid: error-suppression-field-read
  sink(read_name($r));
}
