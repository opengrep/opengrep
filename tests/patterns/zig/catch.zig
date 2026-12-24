fn f() !void {
    // ERROR:
    const a = read() catch |err| return err;
    const b = read() catch 0;
    const c = read() catch |err| return other;
    _ = .{ a, b, c };
}
