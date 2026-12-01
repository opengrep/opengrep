<?php
namespace App;

class Quiet implements Handler {
    public function handle($x) {
        // ok: first-class-callable-interface-method
        sink("fixed");
    }
}
