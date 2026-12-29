fn f(x: u8) void {
    // ERROR:
    switch (x) {
        1, 2 => one(),
        3...5 => two(),
        else => unreachable,
    }
    switch (x) {
        1 => one(),
        else => {},
    }
}
