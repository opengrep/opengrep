<?php
function f($xs) {
  foreach ($xs as $x) {
    $y = "ok";
    switch ($x) {
      case 1:
        $y = $source;
        continue 2;
    }
    $y = "ok";
  }
  //ruleid: test-continue-levels
  sink($y);

  foreach ($xs as $x) {
    $z = "ok";
    switch ($x) {
      case 1:
        $z = $source;
        continue;
    }
    $z = "ok";
  }
  //ok: test-continue-levels
  sink($z);
}
