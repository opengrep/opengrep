use mongodb::Collection;

pub fn query(col: Collection<User>, q: String) {
    // ruleid: generic-type-import
    col.find(q);
}
