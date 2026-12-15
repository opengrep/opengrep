use reqwest::Client;

// A type argument is a type, here an imported one.
// ERROR:
fn imported(client: Option<Client>) {}

fn other_path(client: Option<other::Client>) {}
