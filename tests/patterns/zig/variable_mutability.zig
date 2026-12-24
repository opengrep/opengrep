fn f() void {
    // ERROR:
    var a = first();
    const b = first();
    _ = .{ &a, b };
}
