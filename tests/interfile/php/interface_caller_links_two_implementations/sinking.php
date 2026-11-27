<?php
namespace App;

class Sinking implements Store {
    public function m($v) {
        // ruleid: interface-caller-links-two-implementations
        sink($v);
        // ok: interface-caller-links-two-implementations
        sink("fixed");
    }
}
