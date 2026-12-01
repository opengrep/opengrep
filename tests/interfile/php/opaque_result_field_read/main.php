<?php
class Main {
    function tainted(Repo $repo) {
        $params = new stdClass();
        $params->id = $_GET["id"];
        $params->title = "fixed";
        // ruleid: opaque-result-field-read
        sink($repo->readTitle($params));
    }

    function clean(Repo $repo) {
        $params = new stdClass();
        $params->id = "fixed";
        $params->title = "fixed";
        // ok: opaque-result-field-read
        sink($repo->readTitle($params));
    }
}
