fn f(x: bool) void {
    // ERROR:
    if (x) {
        bar();
        foo();
    }
    if (x) {
        bar();
    }
}
