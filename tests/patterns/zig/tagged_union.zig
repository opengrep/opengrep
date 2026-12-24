// ERROR:
const Tagged = union(enum) {
    a: u8,
    b: u16,
};
const Bare = union {
    a: u8,
    b: u16,
};
