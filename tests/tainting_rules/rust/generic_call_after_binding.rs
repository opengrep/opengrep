use util::decode;

// The binding of the loop pattern is in scope in the loop only: a call after
// it refers to the import.
fn callee_is_not_the_binding() {
    for decode in source() {
        drop(decode);
    }
    let y = decode::<String>(1);
    // ok: taint
    sink(y);
    let z = decode(2);
    // ok: taint
    sink(z);
}

fn argument_is_tainted() {
    let y = decode::<String>(source());
    // ruleid: taint
    sink(y);
}
