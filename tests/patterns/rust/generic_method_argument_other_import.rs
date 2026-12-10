use reqwest::*;
use other::Client;

// The import of `Client` takes precedence over the glob import.
fn caller(s: S) {
    s.get::<Client>();
}
