const Client = @import("lib.zig").Client;

const Server = struct {
    client: Client,

    pub fn handle(self: *Server) void {
        self.client.send(source());
    }
};
