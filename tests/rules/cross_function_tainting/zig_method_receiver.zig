const Named = struct {
    fn second(self: *Named, a: []const u8, b: []const u8) void {
        _ = self;
        // ok: zig-method-receiver
        sink(a);
        // ruleid: zig-method-receiver
        sink(b);
    }

    fn associated(a: []const u8, b: []const u8) void {
        // ok: zig-method-receiver
        sink(a);
        // ruleid: zig-method-receiver
        sink(b);
    }

    fn call(self: *Named) void {
        self.second("a", source());
        Named.associated("a", source());
    }
};

const Aliased = struct {
    const Self = @This();

    fn second(self: Self, a: []const u8, b: []const u8) void {
        _ = self;
        // ok: zig-method-receiver
        sink(a);
        // ruleid: zig-method-receiver
        sink(b);
    }

    fn call(self: Self) void {
        self.second("a", source());
    }
};
