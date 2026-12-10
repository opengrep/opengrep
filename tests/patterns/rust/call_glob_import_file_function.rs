use a::*;

// The function of the file shadows the glob import, before its declaration
// too.
fn caller(x: u8) {
    helper(x);
}

fn helper(x: u8) {}
