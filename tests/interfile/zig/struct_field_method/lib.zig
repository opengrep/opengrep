pub const Client = struct {
    pub fn send(self: *Client, value: []const u8) void {
        _ = self;
        // ruleid: struct-field-method
        sink(value);
    }
};

pub const Other = struct {
    pub fn send(self: *Other, value: []const u8) void {
        _ = self;
        // ok: struct-field-method
        sink(value);
    }
};
