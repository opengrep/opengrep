use m::*;

// A glob import may bring the tuple struct into scope.
fn imported() {
    // ERROR:
    Wrapper(1);
}

// The constructor of the tuple struct of the block shadows the glob import.
fn shadowed() {
    struct Wrapper(u8);
    Wrapper(2);
}
