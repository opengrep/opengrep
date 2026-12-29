pub struct Client {}

impl Client {
    pub fn send(&self, value: String) {
        // ruleid: struct-field-method
        sink(value);
    }
}

pub struct Other {}

impl Other {
    pub fn send(&self, value: String) {
        // ok: struct-field-method
        sink(value);
    }
}
