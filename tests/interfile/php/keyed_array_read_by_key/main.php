<?php
class Main {
    function keyOfTaintedValue(Picker $p) {
        // ruleid: keyed-array-read-by-key
        sink($p->pickId($_GET["x"]));
    }

    function keyOfCleanValue(Picker $p) {
        // ok: keyed-array-read-by-key
        sink($p->pickTitle($_GET["x"]));
    }
}
