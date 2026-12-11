fn fetch<T>() -> String {
    source()
}

fn clean<T>() -> String {
    String::new()
}

// A call with generic arguments refers to the function, not to a binding of
// the same identifier.
fn tainted_after_binding(xs: Vec<u8>) {
    for fetch in xs {
        drop(fetch);
    }
    let y = fetch::<String>();
    // ruleid: generic_call_after_binding_rust
    sink(y);
}

fn clean_after_binding() {
    for clean in source() {
        drop(clean);
    }
    let y = clean::<String>();
    // ok: generic_call_after_binding_rust
    sink(y);
}
