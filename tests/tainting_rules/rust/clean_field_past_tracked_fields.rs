fn struct_expression() {
    let mut c = Config {
        src: source(),
        f1: clean(),
        f2: clean(),
        f3: clean(),
        f4: clean(),
        f5: clean(),
        f6: clean(),
        f7: clean(),
        f8: clean(),
        f9: clean(),
        f10: clean(),
    };
    c.other = clean();
    // ruleid: taint
    sink(c.src);
    // ok: taint
    sink(c.f1);
}

fn struct_update() {
    let mut c = Config {
        src: source(),
        f1: clean(),
        f2: clean(),
        f3: clean(),
        f4: clean(),
        f5: clean(),
        f6: clean(),
        f7: clean(),
        f8: clean(),
        f9: clean(),
        f10: clean(),
        ..base()
    };
    c.other = clean();
    // ruleid: taint
    sink(c.src);
    // ok: taint
    sink(c.f1);
}
