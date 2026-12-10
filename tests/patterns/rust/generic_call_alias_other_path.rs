use a::bar as foo;

// `foo` is an alias of `a::bar`: no item is `a::foo`.
fn caller(x: u8) {
    foo::<u8>(x);
}
