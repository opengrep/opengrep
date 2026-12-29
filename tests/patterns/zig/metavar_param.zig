// ERROR:
fn one(a: u8) void {
    use(a);
}

// ERROR:
fn two(a: []const u8, b: u8) void {
    use(a, b);
}

const Client = struct {
    // ERROR:
    fn send(self: *Client) void {
        use(self);
    }
};

fn none() void {}
