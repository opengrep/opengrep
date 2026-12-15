func f(n: Int) {
    // MATCH:
    let a = 1..<n
    let b = 1...n
    let c = ..<n
}
