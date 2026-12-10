use a::foo;

// A call with generic arguments refers to the imported function.
fn caller(x: u8) {
    // ERROR:
    foo::<u8>(x);
    b::foo::<u8>(x);
    // `foo` is a member of `u8`, with no generic argument.
    <u8>::foo(x);
    <u8 as Bar>::foo(x);
}

// The function item of the block shadows the import.
fn shadowed(x: u8) {
    fn foo<T>(x: T) {}
    foo::<u8>(x);
}
