fn fallible() ![]const u8 {
    return source();
}

fn optional() ?[]const u8 {
    return source();
}

fn clean() ![]const u8 {
    return "x";
}

fn withTry() !void {
    // ruleid: zig-unwrapped-return
    sink(try fallible());
    // ok: zig-unwrapped-return
    sink(try clean());
}

fn withCatch() void {
    const value = fallible() catch return;
    // ruleid: zig-unwrapped-return
    sink(value);
}

fn withOrelse() void {
    const value = optional() orelse return;
    // ruleid: zig-unwrapped-return
    sink(value);
}

fn withCapture() void {
    if (optional()) |value| {
        // ruleid: zig-unwrapped-return
        sink(value);
    }
}
