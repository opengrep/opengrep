<?php
class Repo {
    function readTitle($params) {
        $row = query($params);
        return $row->title;
    }
}
