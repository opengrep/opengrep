fn f(x: Kind) void {
    // ERROR:
    switch (x) {
        .safe => one(),
        .dangerous => two(),
        .other => {},
    }
    switch (x) {
        .safe => one(),
        else => {},
    }
}
