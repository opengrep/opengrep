// A `use` declaration in a block is in scope in that block only.
fn imported(x: u8) {
    use m::make;
    // ERROR:
    make(x);
}

fn other(x: u8) {
    make(x);
}
