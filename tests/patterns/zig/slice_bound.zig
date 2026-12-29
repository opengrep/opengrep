fn f(items: []const u8, n: usize) void {
    // ERROR:
    use(items[0 .. n - 1]);
    use(items[1 .. n - 1]);
}
