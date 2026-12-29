fn f(self: *Self, done: bool) void {
    // ERROR:
    if (!self.done) return;
    if (!done) return;
    if (self.done) return;
}
