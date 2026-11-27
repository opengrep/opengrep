<?php
class Store {
    function read($p) {
        $p->a = "fixed";
        return $p->b;
    }
}
