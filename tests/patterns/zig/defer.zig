fn f(gpa: Allocator) !void {
    // ERROR:
    const buf = try gpa.alloc(u8, 4);
    use(buf);
    defer gpa.free(buf);
}

fn g(gpa: Allocator) !void {
    const buf = try gpa.alloc(u8, 4);
    use(buf);
}
