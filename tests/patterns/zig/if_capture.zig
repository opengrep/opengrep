fn f(x: ?u8) void {
    // ERROR:
    if (x) |v| {
        use(v);
    }
    if (ready) {
        use(x);
    }
}
