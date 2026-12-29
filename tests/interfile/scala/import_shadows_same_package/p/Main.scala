package p

import other.Foo
import other.Bar

class Main(f: Foo, b: Bar) {
  def a(): Unit = {
    // ruleid: import-shadows-same-package
    sink(new Foo().run(source()))
    // ruleid: import-shadows-same-package
    sink(f.run(source()))

    // ok: import-shadows-same-package
    sink(new Bar().run(source()))
    // ok: import-shadows-same-package
    sink(b.run(source()))
  }
}
