fn f(n: u8) void {
    var total: u8 = 0;
    // ERROR:
    total +%= n;
    total += n;
    total +|= n;
    total = total +% n;
}
