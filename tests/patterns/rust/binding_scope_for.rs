use a::decode;

// The binding of the loop pattern is in scope in the loop body only.
fn caller(xs: Xs) {
    for decode in xs {
        decode(1);
    }
    // ERROR:
    decode(2);
}
