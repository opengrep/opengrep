struct S { a: String, b: String }

fn tainted_field_is_overridden() {
    let mut base = make();
    base.a = source();
    let s = S { a: String::new(), ..base };
    // ok: taint
    sink(s.b);
    // ok: taint
    sink(s);
}

fn tainted_field_is_kept() {
    let mut base = make();
    base.b = source();
    let s = S { a: String::new(), ..base };
    // ruleid: taint
    sink(s);
}
