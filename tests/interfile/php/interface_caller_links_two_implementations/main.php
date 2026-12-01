<?php
namespace App;

function relay(Store $from, Store $to) {
    $to->m($from->m(1));
}
