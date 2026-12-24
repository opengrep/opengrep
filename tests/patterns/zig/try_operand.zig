fn f() !void {
    // ERROR:
    const a = try foo() orelse 0;
    const b = try (foo() orelse 0);
    _ = .{ a, b };
}
