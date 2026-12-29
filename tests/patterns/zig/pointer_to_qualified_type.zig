// ERROR:
fn list(items: *std.ArrayList) void {
    use(items);
}

fn value(items: std.ArrayList) void {
    use(items);
}

fn slice(items: []std.ArrayList) void {
    use(items);
}
