use a::foo;

fn imported(x: u8) {
    // ERROR:
    foo(x);
}

// The function item of the block shadows the import, before its
// declaration too.
fn shadowed(x: u8) {
    foo(x);
    fn foo(x: u8) {}
}
