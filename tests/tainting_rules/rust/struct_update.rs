struct S { a: String, b: String }

fn base_supplies_field(clean: String) {
    let base = S { a: clean, b: source() };
    let s = S { a: String::new(), ..base };
    // ruleid: taint
    sink(s.b);
}

fn listed_field_overrides_base(clean: String) {
    let base = S { a: source(), b: clean };
    let s = S { a: String::new(), ..base };
    // ok: taint
    sink(s.a);
}
