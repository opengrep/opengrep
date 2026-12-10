use reqwest::Client;

// The generic arguments of a method call are types.
fn caller(s: S) {
    // ERROR:
    s.get::<Client>();
    s.get::<other::Client>();
}
