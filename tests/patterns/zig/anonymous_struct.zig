fn f() void {
    // ERROR:
    connect(.{ .host = "x" });
    // ERROR:
    connect(.{ 1, 2 });
    // ERROR:
    connect(.{});
    connect(options);
}
