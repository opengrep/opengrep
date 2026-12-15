use mongodb::Collection;

// A variable is a value: the type `Collection<User>` is the import.
fn caller(q: Q) {
    let Collection = 1;
    let col: Collection<User> = make();
    // ERROR:
    col.find(q);
}
