const std = @import("std");

fn run(gpa: std.mem.Allocator, input: ?[]const u8) !u32 {
    const bytes = input orelse return error.Empty;
    var total: u32 = 0;
    total += 1;
    total +%= 2;
    total -|= 1;
    total <<= 1;
    const wrapped = total *% 3;
    const zeros = [_]u8{0} ** 3;
    const joined = "ab" ++ "cd";
    const chosen = if (total > 0) total else 0;
    const item = input.?[0];
    const slice = bytes[1..];
    const sentinel = bytes[0..2 :0];
    const ptr = &total;
    ptr.* += 1;
    const buf = try gpa.alloc(u8, 16);
    errdefer gpa.free(buf);
    defer {
        gpa.free(buf);
    }
    const parsed = std.fmt.parseInt(u32, bytes, 10) catch |err| switch (err) {
        error.Overflow => std.math.maxInt(u32),
        error.InvalidCharacter => return err,
    };
    const lit = [_]u8{ 1, 2, 3 };
    const tuple = .{ 1, "two", 'c', 3.5, 0x1f, 0b101, 1_000 };
    const point: struct { x: u8, y: u8 } = .{ .x = 1, .y = 2 };
    const multi =
        \\first line
        \\second line
    ;
    const label = blk: {
        if (total == 0) break :blk @as(u32, 1);
        break :blk total;
    };
    const big: u64 = @intCast(label);
    const t: type = @TypeOf(big);
    _ = .{ wrapped, zeros, joined, chosen, item, slice, sentinel, parsed, lit, tuple, point, multi, t };
    return label;
}

fn clobber() void {
    asm volatile ("syscall"
        : [ret] "={rax}" (-> usize),
        : [number] "{rax}" (1),
        : .{ .rcx = true, .memory = true });
}
