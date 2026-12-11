use krate::cache;

// The first segment of a path is a module or a type: it is not the
// parameter of the same identifier.
// ERROR:
fn run(cache: cache::Cache) {}

fn other_path(cache: other::Cache) {}
