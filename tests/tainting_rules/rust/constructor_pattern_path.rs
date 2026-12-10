// The constructor of a pattern may be qualified or have generic arguments.
fn qualified() {
    match source() {
        Message::Text(t) => {
            // ruleid: taint
            sink(t);
        }
        Message::Empty => {}
    }
}

fn generic_arguments() {
    match source() {
        Wrapper::<String>(w) => {
            // ruleid: taint
            sink(w);
        }
    }
}

fn clean_scrutinee(m: Message) {
    match m {
        Message::Text(t) => {
            // ok: taint
            sink(t);
        }
        Message::Empty => {}
    }
}
