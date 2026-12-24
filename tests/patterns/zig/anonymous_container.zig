fn Struct() type {
    // ERROR:
    return struct { a: u8 };
}
fn Enum() type {
    return enum { a };
}
fn Packed() type {
    return packed struct { a: u8 };
}
