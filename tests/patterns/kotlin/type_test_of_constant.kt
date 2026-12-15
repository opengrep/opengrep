fun f() {
    val x = "abc"
    val b = x is String
    foo(b)
    val c = x !is String
    foo(c)
    // MATCH:
    foo(x)
}
