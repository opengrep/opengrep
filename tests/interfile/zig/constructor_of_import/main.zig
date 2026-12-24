const lib = @import("lib.zig");

pub fn main() void {
    const client = lib.Client.init();
    client.send(source());
}
