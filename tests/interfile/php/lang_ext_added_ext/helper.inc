<?php
function store($x) {
  // ruleid: test
  sink($x);
}

function store_constant() {
  // ok: test
  sink("constant");
}
