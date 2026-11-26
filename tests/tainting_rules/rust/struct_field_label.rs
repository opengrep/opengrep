struct S { a: String, b: String }

fn local_of_the_field_label(base: S) {
    let a = source();
    let s = S { a: String::new(), ..base };
    // ruleid: taint
    sink(a);
}

fn field_of_the_label() {
    let a = source();
    let s = S { a: String::new(), b: a };
    // ok: taint
    sink(s.a);
}
