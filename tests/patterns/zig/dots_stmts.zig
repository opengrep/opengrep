fn f() void {
    // ERROR:
    const v = get();
    log();
    eval(v);
}

fn g() void {
    const v = get();
    eval(other);
    _ = v;
}
