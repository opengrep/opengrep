use mongodb::Collection;

// The self type of a qualified path is a type.
fn caller() {
    // ERROR:
    <Collection<User> as Default>::default();
    <other::Collection<User> as Default>::default();
}
