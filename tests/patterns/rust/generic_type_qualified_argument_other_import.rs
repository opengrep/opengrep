use reqwest::*;
use other::Client;
use actix_web::web;

// The import of `Client` takes precedence over the glob import.
fn qualified(client: web::Data<Client>) {}
