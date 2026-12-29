fn freedThenUsed(gpa: Allocator) !void {
    const buf = try gpa.alloc(u8, 8);
    gpa.free(buf);
    // ruleid: use_after_free
    use(buf);
}

fn freedOnExit(gpa: Allocator) !void {
    const buf = try gpa.alloc(u8, 8);
    defer gpa.free(buf);
    // ok: use_after_free
    use(buf);
}

fn freedOnError(gpa: Allocator) !void {
    const buf = try gpa.alloc(u8, 8);
    errdefer gpa.free(buf);
    // ok: use_after_free
    use(buf);
}

fn freedOnErrorOfNestedBlock(gpa: Allocator) !void {
    const buf = try gpa.alloc(u8, 8);
    {
        errdefer gpa.free(buf);
        try work();
    }
    // ok: use_after_free
    use(buf);
}

fn freedOnOneBranch(gpa: Allocator) !void {
    const buf = try gpa.alloc(u8, 8);
    if (check()) {
        gpa.free(buf);
        return;
    }
    // ok: use_after_free
    use(buf);
}

fn returnOperandRunsBeforeDefer(gpa: Allocator) !usize {
    const buf = try gpa.alloc(u8, 8);
    defer gpa.free(buf);
    // ok: use_after_free
    return use(buf);
}

fn breakOperandRunsBeforeDefer(gpa: Allocator) !usize {
    return blk: {
        const buf = try gpa.alloc(u8, 8);
        defer gpa.free(buf);
        // ok: use_after_free
        break :blk use(buf);
    };
}

fn freedThenReturned(gpa: Allocator) !usize {
    const buf = try gpa.alloc(u8, 8);
    gpa.free(buf);
    // ruleid: use_after_free
    return use(buf);
}

fn lastDeferRunsFirst(gpa: Allocator) !void {
    const buf = try gpa.alloc(u8, 8);
    // ruleid: use_after_free
    defer use(buf);
    defer gpa.free(buf);
}

fn firstDeferRunsLast(gpa: Allocator) !void {
    const buf = try gpa.alloc(u8, 8);
    defer gpa.free(buf);
    // ok: use_after_free
    defer use(buf);
}

fn deferRunsAfterLaterErrdefer(gpa: Allocator, buf: []u8) !void {
    // ruleid: use_after_free
    defer use(buf);
    errdefer gpa.free(buf);
    try work();
}

fn deferRunsBeforeEarlierErrdefer(gpa: Allocator, buf: []u8) !void {
    errdefer gpa.free(buf);
    // ok: use_after_free
    defer use(buf);
    try work();
}
