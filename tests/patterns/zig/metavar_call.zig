fn f() void {
    // ERROR:
    foo(1, 2);
    // ERROR:
    a.b.c(1, 2);
    foo(2, 1);
}
