fn f() void {
    // ERROR:
    foo("hello");
    // ERROR:
    foo("");
    foo(hello);
}
