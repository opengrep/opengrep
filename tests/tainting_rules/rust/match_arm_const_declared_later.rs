fn const_declared_later() {
    let x = source();
    match x {
        // ok: taint
        LATE => sink(LATE),
        _ => {}
    }
}

fn binding() {
    let x = source();
    match x {
        // ruleid: taint
        y => sink(y),
    }
}

const LATE: i32 = 2;
