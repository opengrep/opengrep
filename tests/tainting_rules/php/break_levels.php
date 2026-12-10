<?php
function f($xs) {
  foreach ($xs as $x) {
    foreach ($xs as $z) {
      $y = $source;
      break 1;
    }
    $y = "ok";
  }
  //ok: test-break-levels
  sink($y);

  foreach ($xs as $x) {
    foreach ($xs as $z) {
      $w = $source;
      break 2;
    }
    $w = "ok";
  }
  //ruleid: test-break-levels
  sink($w);
}
