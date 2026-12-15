use http::Request;

// ERROR:
fn imported(req: Request) {}

// The type parameter of the trait shadows the import.
trait Service<Request> {
    fn call(&self, req: Request) {}
}
