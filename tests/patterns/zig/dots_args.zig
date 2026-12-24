fn f() void {
    // ERROR:
    foo(1, 2, 5);
    // ERROR:
    foo(5);
    foo(5, 1);
}
