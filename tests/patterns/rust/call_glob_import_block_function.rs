use a::*;

// A glob import may bring the function into scope.
fn caller(x: u8) {
    // ERROR:
    helper(x);
}

// The function item of the block shadows the glob import.
fn shadowed(x: u8) {
    helper(x);
    fn helper(x: u8) {}
}
