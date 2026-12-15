use reqwest::*;
use other::Client;

// The import of `Client` takes precedence over the glob import.
fn imported(client: Option<Client>) {}
