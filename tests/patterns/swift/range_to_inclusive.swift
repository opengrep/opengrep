func f(n: Int, xs: [Int]) {
    // MATCH:
    let a = xs[...n]
    let b = xs[..<n]
    let c = xs[n...]
}
