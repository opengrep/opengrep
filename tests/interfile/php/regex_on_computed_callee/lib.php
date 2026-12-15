<?php

function run($x) {
    $t = "tem";
    // ruleid: regex-on-computed-callee
    "sys{$t}"($x);
}

function run_other($x) {
    $t = "tf";
    // ok: regex-on-computed-callee
    "prin{$t}"($x);
}
