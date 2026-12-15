use std::io::{self as stdio};

// `self as stdio` imports `std::io` with the identifier `stdio`.
fn caller() {
    // ERROR:
    stdio::stdin();
    io::stdin();
}
