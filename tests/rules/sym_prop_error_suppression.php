<?php

function suppressed($p) {
  $s = @stat($p);
  // ruleid: sym-prop-error-suppression
  foo($s);
}

function not_suppressed($p) {
  $t = stat($p);
  // ok: sym-prop-error-suppression
  foo($t);
}
