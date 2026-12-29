package p

import other.Foo
import other.Bar

class Main(val f: Foo, val b: Bar) {
    fun a() {
        // ruleid: import-shadows-same-package
        sink(f.run(source()))

        // ok: import-shadows-same-package
        sink(b.run(source()))
    }
}
