pub const Client = struct {
    pub fn open(value: []const u8) void {
        // ruleid: container-function
        sink(value);
    }

    pub fn send(self: *Client, value: []const u8) void {
        _ = self;
        // ruleid: container-function
        sink(value);
    }
};

pub const Other = struct {
    pub fn open(value: []const u8) void {
        // ok: container-function
        sink(value);
    }

    pub fn send(self: *Other, value: []const u8) void {
        _ = self;
        // ok: container-function
        sink(value);
    }
};
