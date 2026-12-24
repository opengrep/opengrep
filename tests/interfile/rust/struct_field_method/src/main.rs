mod client;

use client::Client;

struct Server {
    client: Client,
}

impl Server {
    fn handle(&self) {
        self.client.send(source());
    }
}
