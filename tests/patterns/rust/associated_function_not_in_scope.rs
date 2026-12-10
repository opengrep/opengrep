use serde_json::from_str;

struct A;

// An associated function is not in scope by its identifier alone:
// `from_str` is the import.
impl FromStr for A {
    fn from_str(s: &str) -> R {
        // ERROR:
        from_str(s)
    }
}

fn caller(s: &str) {
    // ERROR:
    from_str(s);
    A::from_str(s);
}
