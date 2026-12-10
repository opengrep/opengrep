<?php

function fill(&$r) {
  $r = wrap(wrap(source()));
}

function fill_clean(&$r) {
  $r = wrap(wrap("safe"));
}

function caller() {
  fill($a);
  // ruleid: liveness-reference
  sink($a);
}

function caller_clean() {
  fill_clean($a);
  // ok: liveness-reference
  sink($a);
}
