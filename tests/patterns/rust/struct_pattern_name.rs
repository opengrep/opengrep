fn f(e: E) {
    //ERROR: match
    let S { a: x } = e;
    let T { a: y } = e;
    let E::V { a: z } = e;
}
