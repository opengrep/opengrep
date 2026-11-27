<?php
namespace App;

class Sinking implements Handler {
    public function handle($x) {
        // todoruleid: first-class-callable-interface-method
        sink($x);
    }
}
