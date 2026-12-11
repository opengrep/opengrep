use mongodb::*;
use other::Collection;

// The import of `Collection` takes precedence over the glob import.
fn imported(col: Collection<User>, q: Q) {
    col.find(q);
}
