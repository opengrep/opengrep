fn f(name: []const u8, count: u32) void {
    // ERROR:
    consume(name);
    consume(count);
}
