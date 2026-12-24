fn f(x: *?u8) void {
    // ERROR:
    if (x.*) |*v| {
        v.* = 1;
    }
    if (x.*) |v| {
        use(v);
    }
}
