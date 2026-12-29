fn f() void {
    // ERROR:
    const a = Config{ .host = "x", .verify = false };
    // ERROR:
    const b = Config{ .verify = false, .port = 1 };
    const c = Config{ .verify = true };
    const d = Other{ .verify = false };
    _ = .{ a, b, c, d };
}
