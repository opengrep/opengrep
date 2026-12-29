fn f(x: ?u8) void {
    // ERROR:
    const a = x orelse unreachable;
    const b = x orelse 0;
    const c = read() catch unreachable;
    _ = .{ a, b, c };
}
