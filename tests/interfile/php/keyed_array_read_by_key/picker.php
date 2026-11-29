<?php
class Picker {
    function pickId($x) {
        $a = ['id' => $x, 'title' => 'fixed'];
        return $a['id'];
    }

    function pickTitle($x) {
        $a = ['id' => $x, 'title' => 'fixed'];
        return $a['title'];
    }
}
