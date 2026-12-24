fn list(gpa: Allocator) !void {
    var tainted: ArrayList = .empty;
    try tainted.append(gpa, source());
    // ruleid: zig-container-methods
    sink(tainted.pop());

    var clean: ArrayList = .empty;
    try clean.append(source(), "x");
    // ok: zig-container-methods
    sink(clean.pop());
}

fn managedList(gpa: Allocator) !void {
    var tainted = Managed.init(gpa);
    try tainted.append(source());
    // ruleid: zig-container-methods
    sink(tainted.items);

    var clean = Managed.init(gpa);
    try clean.append("x");
    // ok: zig-container-methods
    sink(clean.items);
}

fn insertAtIndex(gpa: Allocator) !void {
    var tainted: ArrayList = .empty;
    try tainted.insert(gpa, 0, source());
    // ruleid: zig-container-methods
    sink(tainted.items);

    var clean: ArrayList = .empty;
    try clean.insert(gpa, source(), "x");
    // ok: zig-container-methods
    sink(clean.items);
}

fn map(gpa: Allocator) !void {
    var tainted: StringHashMap = .empty;
    try tainted.put(gpa, "key", source());
    // ruleid: zig-container-methods
    sink(tainted.get("key"));

    var clean: StringHashMap = .empty;
    try clean.put(gpa, "key", "x");
    // ok: zig-container-methods
    sink(clean.get("key"));

    var taintedKey: StringHashMap = .empty;
    try taintedKey.put(gpa, source(), "x");
    // ok: zig-container-methods
    sink(taintedKey.get("key"));
}
