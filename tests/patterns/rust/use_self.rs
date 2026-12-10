use actix_web::web::{self, Data};

// `self` in the list imports `actix_web::web`.
fn caller(x: X) {
    // ERROR:
    web::block(x);
    other::block(x);
}
