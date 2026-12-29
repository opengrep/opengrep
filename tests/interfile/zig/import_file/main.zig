const local = @import("run.zig");
const nested = @import("dir/run.zig");

pub fn main() void {
    local.run("x");
    nested.run(source());
}
