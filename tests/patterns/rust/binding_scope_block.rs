use a::decode;

// A variable of a block is in scope in the block only.
fn caller() {
    {
        let decode = make();
        decode(1);
    }
    // ERROR:
    decode(2);
}
