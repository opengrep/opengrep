use a::bar as foo;

// `foo` is an alias of `a::bar`.
fn caller(x: u8) {
    // ERROR:
    foo::<u8>(x);
    b::bar::<u8>(x);
}
