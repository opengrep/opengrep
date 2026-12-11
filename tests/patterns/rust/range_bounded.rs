fn f(n: i32) {
    // MATCH:
    let a = 1..n;
    let b = ..n;
    let c = n..;
}
