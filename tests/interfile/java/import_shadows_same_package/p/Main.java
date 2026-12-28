package p;

import other.Foo;
import other.Bar;

public class Main {
    Foo f;
    Bar b;

    void a(Main m) {
        // ruleid: import-shadows-same-package
        sink(new Foo().run(source()));
        // ruleid: import-shadows-same-package
        sink(f.run(source()));
        // ruleid: import-shadows-same-package
        sink(this.f.run(source()));
        // ruleid: import-shadows-same-package
        sink(m.f.run(source()));

        // ok: import-shadows-same-package
        sink(new Bar().run(source()));
        // ok: import-shadows-same-package
        sink(b.run(source()));
        // ok: import-shadows-same-package
        sink(this.b.run(source()));
        // ok: import-shadows-same-package
        sink(m.b.run(source()));
    }
}
