fn tryExpression() !void {
    const x = try source();
    // ruleid: control_flow
    sink(x);
}

fn codeAfterOrelseReturn() void {
    const value = lookup() orelse return;
    _ = value;
    // ruleid: control_flow
    sink(source());
}

fn orelseEitherSide() void {
    const x = source() orelse "default";
    // ruleid: control_flow
    sink(x);
    const y = lookup() orelse source();
    // ruleid: control_flow
    sink(y);
}

fn codeAfterCatchReturn() !void {
    const file = open() catch |err| return err;
    _ = file;
    // ruleid: control_flow
    sink(source());
}

fn catchEitherSide() void {
    const x = source() catch "default";
    // ruleid: control_flow
    sink(x);
    const y = open() catch blk: {
        break :blk source();
    };
    // ruleid: control_flow
    sink(y);
}

fn catchHandlerNotAlwaysRun() void {
    var x: []const u8 = source();
    work() catch {
        x = "clean";
    };
    // ruleid: control_flow
    sink(x);
}

fn labeledBlock() void {
    const x = blk: {
        const a = source();
        break :blk a;
    };
    // ruleid: control_flow
    sink(x);
}

fn codeAfterLabeledBlock() void {
    blk: {
        if (check()) break :blk;
        return;
    }
    // ruleid: control_flow
    sink(source());
}

fn labeledBlockTwoBreaks() void {
    const x = blk: {
        if (check()) break :blk source();
        break :blk "safe";
    };
    // ruleid: control_flow
    sink(x);
}

fn labeledBlockDiscards() void {
    const x = blk: {
        _ = source();
        break :blk "safe";
    };
    // ok: control_flow
    sink(x);
}

fn loopValue(items: []const []const u8) void {
    const x = for (items) |item| {
        if (item.len > 0) break source();
    } else "none";
    // ruleid: control_flow
    sink(x);
}

fn loopElseValue(items: []const []const u8) void {
    const x = for (items) |item| {
        if (item.len > 0) break "found";
    } else source();
    // ruleid: control_flow
    sink(x);
}

fn codeAfterLoopElse(items: []const []const u8) void {
    for (items) |item| {
        if (item.len > 0) break;
    } else return;
    // ruleid: control_flow
    sink(source());
}

fn breakSkipsLoopElse(items: []const []const u8) void {
    var x: []const u8 = "safe";
    for (items) |item| {
        x = source();
        if (item.len > 0) break;
        x = "safe";
    } else {
        // ok: control_flow
        sink(x);
    }
    // ruleid: control_flow
    sink(x);
}

fn continueOfLoopValue() void {
    var x: []const u8 = "safe";
    const found = outer: while (check()) {
        while (check()) {
            x = source();
            continue :outer;
        }
        return;
    } else "none";
    _ = found;
    // ruleid: control_flow
    sink(x);
}

fn optionalCapture() void {
    if (source()) |value| {
        // ruleid: control_flow
        sink(value);
    }
}

fn whileCapture() void {
    while (source()) |value| {
        // ruleid: control_flow
        sink(value);
    }
}

fn forCapture() void {
    const all = [_][]const u8{ source(), "b" };
    for (all) |item| {
        // ruleid: control_flow
        sink(item);
    }
}

fn switchArms(u: U) void {
    const s = source();
    switch (u) {
        // ruleid: control_flow
        .a => sink(s),
        // ok: control_flow
        .b => sink("safe"),
    }
    switch (source()) {
        // ruleid: control_flow
        .name => |n| sink(n),
        else => {},
    }
    switch (source()) {
        .name => {},
        // ruleid: control_flow
        else => |n| sink(n),
    }
}

fn switchValue(u: U) void {
    const x = switch (u) {
        .a => source(),
        else => "safe",
    };
    // ruleid: control_flow
    sink(x);
}

fn ifValue() void {
    const x = if (check()) source() else "safe";
    // ruleid: control_flow
    sink(x);
}

fn deferredSink() void {
    const x = source();
    // ruleid: control_flow
    defer sink(x);
    work();
}

fn errdeferredSink() !void {
    // ruleid: control_flow
    errdefer sink(source());
    try work();
}

fn labeledBreakOfLoop() void {
    var x: []const u8 = "safe";
    outer: while (check()) {
        while (check()) {
            x = source();
            break :outer;
        }
    }
    // ruleid: control_flow
    sink(x);
}

fn structFields() void {
    const u = User{ .name = source(), .id = "safe" };
    // ruleid: control_flow
    sink(u.name);
    // ok: control_flow
    sink(u.id);
}

fn pointers() void {
    const p = &source();
    // ruleid: control_flow
    sink(p.*);
}

fn wrappingOperators() void {
    var x = source() +% 1;
    // ruleid: control_flow
    sink(x);
    x = 0;
    x +%= source();
    // ruleid: control_flow
    sink(x);
}

fn destructuring() void {
    const a, const b = .{ source(), "safe" };
    // ruleid: control_flow
    sink(a);
    _ = b;
}

fn overwritten() void {
    var x: []const u8 = source();
    x = "clean";
    // ok: control_flow
    sink(x);
}

fn afterReturn() void {
    var x: []const u8 = "safe";
    if (check()) {
        x = source();
        return;
    }
    // ok: control_flow
    sink(x);
}

test "a test block is analyzed" {
    const x = source();
    // ruleid: control_flow
    sink(x);
}

const Server = struct {
    pub fn handle(self: *Server) void {
        const x = source();
        // ruleid: control_flow
        sink(x);
    }
};

fn breakOfSeveralOperandsSkipsElse(items: []const u8) void {
    for (items, 0..) |item, i| {
        if (item == i) break;
    } else return;
    // ruleid: control_flow
    sink(source());
}

fn elseOfSeveralOperandsReturns(items: []const u8) void {
    for (items, 0..) |item, i| {
        _ = item + i;
    } else return;
    // ok: control_flow
    sink(source());
}

fn breakInElseLeavesEnclosingLoop(items: []const u8) void {
    const outer = for (items) |_| {
        const inner = for (items) |_| {
            if (check()) break "safe";
        } else break source();
        // ok: control_flow
        sink(inner);
    } else "safe";
    // ruleid: control_flow
    sink(outer);
}

fn labeledSwitchValue(n: u8) void {
    const x = again: switch (n) {
        1 => source(),
        2 => continue :again 1,
        else => "safe",
    };
    // ruleid: control_flow
    sink(x);
}

fn breakInLabeledSwitchLeavesLoop(items: []const u8) void {
    const x = for (items) |item| {
        const y = again: switch (item) {
            1 => break source(),
            2 => continue :again 1,
            else => "safe",
        };
        // ok: control_flow
        sink(y);
    } else "safe";
    // ruleid: control_flow
    sink(x);
}
