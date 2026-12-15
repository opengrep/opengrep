use actix_web::web;

// The first segment of the call with generic arguments is imported.
fn caller(x: X) {
    // ERROR:
    web::block::<F, R>(x);
    other::block::<F, R>(x);
}
