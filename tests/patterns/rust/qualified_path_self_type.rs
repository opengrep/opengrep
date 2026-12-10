fn caller(s: &str) {
    // ERROR:
    <u32>::from_str(s);
    // ERROR:
    <u32 as FromStr>::from_str(s);
    // `u32` is a generic argument here, not a self type.
    from_str::<u32>(s);
}
