use std::collections::HashMap as Map;

// `Map` is an alias of `std::collections::HashMap`.
// ERROR:
fn aliased(m: Map<String, u8>) {}

fn other_path(m: other::HashMap<String, u8>) {}
