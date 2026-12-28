<?php
namespace P;

use Other\Foo;
use Other\Bar;

class Main {
    private Foo $f;
    private Bar $b;

    public function a() {
        // ruleid: import-shadows-same-package
        sink((new Foo())->run($_GET["a"]));
        // ruleid: import-shadows-same-package
        sink($this->f->run($_GET["b"]));

        // ok: import-shadows-same-package
        sink((new Bar())->run($_GET["c"]));
        // ok: import-shadows-same-package
        sink($this->b->run($_GET["d"]));
    }
}
