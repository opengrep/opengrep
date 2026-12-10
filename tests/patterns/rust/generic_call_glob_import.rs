use a::*;

// A glob import may bring the function into scope.
fn caller(x: u8) {
    // ERROR:
    helper::<u8>(x);
}

// The function item of the block shadows the glob import.
fn shadowed(x: u8) {
    helper::<u8>(x);
    fn helper<T>(x: T) {}
}
