fn f() void {
    // ERROR:
    const a = read() catch unreachable;
    const b = read() catch 0;
    const c = read() orelse unreachable;
    _ = .{ a, b, c };
}
