const WithTry = struct {
    fn init() !WithTry {
        return .{};
    }
    fn send(self: WithTry, value: []const u8) void {
        _ = self;
        // ruleid: zig-unwrapped-constructor
        sink(value);
    }
};

const WithCatch = struct {
    fn init() !WithCatch {
        return .{};
    }
    fn send(self: WithCatch, value: []const u8) void {
        _ = self;
        // ruleid: zig-unwrapped-constructor
        sink(value);
    }
};

const WithOrelse = struct {
    fn init() ?WithOrelse {
        return .{};
    }
    fn send(self: WithOrelse, value: []const u8) void {
        _ = self;
        // ruleid: zig-unwrapped-constructor
        sink(value);
    }
};

const NotConstructed = struct {
    fn send(self: NotConstructed, value: []const u8) void {
        _ = self;
        // ok: zig-unwrapped-constructor
        sink(value);
    }
};

fn main() !void {
    const a = try WithTry.init();
    a.send(source());
    const b = WithCatch.init() catch return;
    b.send(source());
    const c = WithOrelse.init() orelse return;
    c.send(source());
}
