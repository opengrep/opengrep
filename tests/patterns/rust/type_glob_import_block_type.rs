use m::*;

// A glob import may bring the type into scope.
// ERROR:
fn imported(c: Coll) {}

// The struct of the block shadows the glob import.
fn shadowed() {
    struct Coll;
    fn inner(c: Coll) {}
}
