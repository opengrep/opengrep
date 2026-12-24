fn f(u: U) void {
    // ERROR:
    switch (u) {
        .a => one(),
        else => |v| use(v),
    }
    switch (u) {
        .a => one(),
        else => two(),
    }
}
