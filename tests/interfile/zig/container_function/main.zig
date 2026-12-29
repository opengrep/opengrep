const lib = @import("lib.zig");

const Local = struct {
    fn emit(value: []const u8) void {
        // ruleid: container-function
        sink(value);
    }
};

pub fn main(client: *lib.Client) void {
    Local.emit(source());
    lib.Client.open(source());
    client.send(source());
}
