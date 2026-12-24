pub fn run(value: []const u8) void {
    // ruleid: import-member
    sink(value);
}

pub const Client = struct {
    pub fn send(self: *Client, value: []const u8) void {
        _ = self;
        // ruleid: import-member
        sink(value);
    }
};
