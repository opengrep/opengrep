const std = @import("std");

fn loops(items: []const u8, maybe: ?*Node) !void {
    var i: usize = 0;
    while (i < items.len) : (i += 1) {
        if (items[i] == 0) continue;
    }
    var node = maybe;
    while (node) |n| {
        node = n.next;
    }
    while (next()) |value| : (advance()) {
        use(value);
    } else |err| {
        return err;
    }
    for (items) |item| use(item);
    for (items, 0..) |item, index| {
        use(item + index);
    } else {
        done();
    }
    for (0..10) |n| use(n);
    const found = outer: for (items) |a| {
        inline for (.{ 1, 2 }) |b| {
            if (a == b) break :outer true;
        }
    } else false;
    _ = found;
}

fn switches(value: Value, c: u8) u32 {
    state: switch (c) {
        0 => continue :state 1,
        1, 2, 3 => {},
        'a'...'z' => |letter| return letter,
        inline 4 => |x| return x,
        else => |other| return other,
    }
    switch (value) {
        .int => |*n| n.* += 1,
        .float => return 0,
        inline else => |_, tag| return @intFromEnum(tag),
    }
    return 0;
}

fn conditions(x: anyerror!?u8) void {
    if (x) |maybe| {
        if (maybe) |*v| {
            v.* += 1;
        } else if (ready) {
            return;
        } else {
            unreachable;
        }
    } else |err| {
        std.log.err("{}", .{err});
    }
    nosuspend finish();
    comptime var n = 0;
    n += 1;
    const a, const b = .{ 1, 2 };
    var d: u8 = undefined;
    d, _ = .{ a, b };
}
