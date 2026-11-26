fn f(n: i32) {
    // MATCH:
    let a = ..n;
    let b = 1..n;
    let c = n..;
}
