use a::decode;

// The binding of the pattern of an arm is in scope in the arm only.
fn caller(o: O) {
    match o {
        Some(decode) => decode(1),
        None => {}
    }
    // ERROR:
    decode(2);
}
