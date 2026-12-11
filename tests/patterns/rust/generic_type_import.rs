use mongodb::Collection;

// A generic type written through an import is the imported type.
fn imported(col: Collection<User>, q: Q) {
    // ERROR:
    col.find(q);
}

fn other_path(col: other::Collection<User>, q: Q) {
    col.find(q);
}

// `Collection` is a member of `Db`, with no generic argument.
fn member_of_type(col: <Db as Store>::Collection, q: Q) {
    col.find(q);
}
