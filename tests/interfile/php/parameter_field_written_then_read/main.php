<?php
class Main {
    function readFieldTainted(Store $s) {
        $o = new stdClass();
        $o->b = $_GET["x"];
        $o->c = "fixed";
        // ruleid: parameter-field-written-then-read
        sink($s->read($o));
    }

    function otherFieldTainted(Store $s) {
        $o = new stdClass();
        $o->b = "fixed";
        $o->c = $_GET["x"];
        // ok: parameter-field-written-then-read
        sink($s->read($o));
    }
}
