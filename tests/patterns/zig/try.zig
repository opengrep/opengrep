fn f() !void {
    // ERROR:
    try foo(1);
    // ERROR:
    const a = try foo();
    foo(1) catch {};
    _ = a;
}
