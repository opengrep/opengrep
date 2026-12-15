fn caller(s: &str) {
    // ERROR:
    from_str::<u32>(s);
    // `u32` is a self type here, not a generic argument.
    <u32>::from_str(s);
    <u32 as FromStr>::from_str(s);
}
