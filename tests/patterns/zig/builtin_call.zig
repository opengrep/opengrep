fn f(p: *anyopaque) void {
    // ERROR:
    const a: *u8 = @ptrCast(p);
    const b: *u8 = @alignCast(p);
    _ = .{ a, b };
}
