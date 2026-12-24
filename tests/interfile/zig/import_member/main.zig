const run = @import("a.zig").run;
const Client = @import("a.zig").Client;

pub fn main(client: *Client) void {
    run(source());
    client.send(source());
}
