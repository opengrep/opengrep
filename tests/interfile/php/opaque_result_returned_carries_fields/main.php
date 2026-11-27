<?php
class Main {
    function tainted(Svc $s) {
        $o = new stdClass();
        $o->bad = $_GET["x"];
        // ruleid: opaque-result-returned-carries-fields
        sink($s->wrapped($o));
    }

    function clean(Svc $s) {
        $o = new stdClass();
        $o->bad = "fixed";
        // ok: opaque-result-returned-carries-fields
        sink($s->wrapped($o));
    }
}
