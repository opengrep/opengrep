fn caller() {
    // ERROR:
    size_of::<u8>(1);
    // A metavariable with generic arguments matches a qualified name.
    // ERROR:
    mem::size_of::<u8>(1);
    mem::size_of(1);
    // `u8` is a self type here, not a generic argument.
    <u8>::size_of(1);
}
