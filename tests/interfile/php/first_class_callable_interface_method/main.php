<?php
namespace App;

function go(Handler $h) {
    array_map($h->handle(...), [$_GET["x"]]);
}
