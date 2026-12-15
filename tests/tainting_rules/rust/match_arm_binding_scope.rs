// The identifier pattern of an arm binds in the arm only: `None` after the
// `match` is not that binding.
fn binding_ends_with_the_arm() {
    match source() {
        None => {}
        Some(_) => {}
    }
    let y = None;
    // ok: taint
    sink(y);
}

fn binding_in_the_arm() {
    match source() {
        x => {
            // ruleid: taint
            sink(x);
        }
    }
}
