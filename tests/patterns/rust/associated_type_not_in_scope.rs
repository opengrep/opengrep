use anyhow::Error;

struct X;

// An associated type is not in scope by its identifier alone: `Error` is
// the import.
impl TryFrom<u8> for X {
    type Error = MyError;

    fn try_from(v: u8) -> Result<X, MyError> {
        todo!()
    }
}

// ERROR:
fn fail() -> Error {
    todo!()
}

fn other_path() -> other::Error {
    todo!()
}
