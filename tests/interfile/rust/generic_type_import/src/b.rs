use other::Collection;

pub fn query(col: Collection<User>, q: String) {
    // ok: generic-type-import
    col.find(q);
}
