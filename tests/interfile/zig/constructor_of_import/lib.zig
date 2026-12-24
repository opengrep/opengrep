pub const Client = struct {
    pub fn init() Client {
        return .{};
    }

    pub fn send(self: Client, value: []const u8) void {
        _ = self;
        // ruleid: constructor-of-import
        sink(value);
    }
};

pub const Other = struct {
    pub fn send(self: Other, value: []const u8) void {
        _ = self;
        // ok: constructor-of-import
        sink(value);
    }
};
