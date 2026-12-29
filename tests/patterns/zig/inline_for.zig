fn f(items: anytype) void {
    // ERROR:
    inline for (items) |i| {
        use(i);
    }
    for (items) |i| {
        use(i);
    }
}
