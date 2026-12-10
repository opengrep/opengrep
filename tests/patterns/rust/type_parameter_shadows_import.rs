use foo::T;

// ERROR:
fn imported(v: T) {}

// The type parameter shadows the import.
fn generic<T>(v: T) {}
