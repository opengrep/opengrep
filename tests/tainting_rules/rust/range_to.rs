fn range_to_tainted_end() {
    let n = source();
    let r = ..n;
    // ruleid: taint
    sink(r);
}

fn range_to_clean_end() {
    let n = source();
    let r = ..5;
    // ok: taint
    sink(r);
}
