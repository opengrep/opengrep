use other::Collection;

// The generic type is imported from another path than the pattern's.
fn imported(col: Collection<User>, q: Q) {
    col.find(q);
}
