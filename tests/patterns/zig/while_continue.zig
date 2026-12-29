fn f() void {
    var i: u8 = 0;
    // ERROR:
    while (i < 10) : (i += 1) {
        use(i);
    }
    // ERROR:
    while (i < 20) {
        i += 1;
    }
}
