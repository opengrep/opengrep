use actix_web::web;

// The first segment of the generic type is imported.
// ERROR:
fn qualified(client: web::Data<Config>) {}

// The first segment of a path is not a parameter.
// ERROR:
fn same_identifier(web: web::Data<Config>) {}

fn unqualified(client: Data<Config>) {}
