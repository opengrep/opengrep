use std::fmt;

struct A;

// The first segment of a path is a module or a type: it is not the
// function of the same identifier.
impl fmt::Display for A {
    // ERROR:
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        todo!()
    }
}

fn other_path() -> other::Result {
    todo!()
}
