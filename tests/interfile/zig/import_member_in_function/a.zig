pub fn run(value: []const u8) void {
    // ruleid: import-member-in-function
    sink(value);
}

pub fn log(value: []const u8) void {
    // ok: import-member-in-function
    sink(value);
}
