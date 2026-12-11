// A `use` declaration is in scope in its whole module, before its line too.
fn caller(x: u8) {
    // ERROR:
    make(x);
    other::make(x);
}

use m::make;
