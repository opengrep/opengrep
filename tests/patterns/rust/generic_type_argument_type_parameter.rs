use foo::T;

// ERROR:
fn imported(v: Vec<T>) {}

// The type argument is the type parameter, which shadows the import.
fn generic<T>(v: Vec<T>) {}
