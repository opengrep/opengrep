use a::decode;

// The binding of the loop pattern is in scope in the loop body only.
fn caller(mut it: It) {
    while let Some(decode) = it.next() {
        decode(1);
    }
    // ERROR:
    decode(2);
}
