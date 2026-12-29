// ERROR:
fn c(p: [*c]u8) void {
    use(p);
}
fn many(p: [*]u8) void {
    use(p);
}
fn one(p: *u8) void {
    use(p);
}
