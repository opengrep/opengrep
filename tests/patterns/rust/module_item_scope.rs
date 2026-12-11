use a::helper;

// The function of the module is in scope in the module only.
mod m {
    pub fn helper(x: u8) {}

    fn inner(x: u8) {
        helper(x);
    }
}

fn caller(x: u8) {
    // ERROR:
    helper(x);
}
