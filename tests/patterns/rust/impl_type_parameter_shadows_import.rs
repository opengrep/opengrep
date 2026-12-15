use foo::T;

struct S<U>(U);

impl S<u8> {
    // ERROR:
    fn imported(v: T) {}
}

// The type parameter of the `impl` block shadows the import.
impl<T> S<T> {
    fn generic(v: T) {}
}
