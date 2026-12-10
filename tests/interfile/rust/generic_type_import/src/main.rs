mod a;
mod b;

fn source() -> String {
    std::env::var("SECRET").unwrap_or_default()
}

fn main() {
    a::query(connect(), source());
    b::query(connect(), source());
}
