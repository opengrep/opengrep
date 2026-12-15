const CMD: i32 = 7;
const FOO: i32 = 1;
struct Unit;
enum E { A, B(i32) }
use E::A;

fn guarded_arm_does_not_fall_through(k: i32) {
    let mut y = 0;
    match k {
        n if n > 0 => { y = taint_source(); }
        _ => {
            // ok: taint-switch-case-rust
            sink(y);
        }
    }
}

fn failed_guard_reaches_later_arm(k: i32) {
    let x = taint_source();
    match k {
        n if n > 0 => { a(n); }
        _ => {
            // ruleid: taint-switch-case-rust
            sink(x);
        }
    }
}

fn guard_reads_the_binding() {
    let k = taint_source();
    match k {
        n if check(n) => {
            // ruleid: taint-switch-case-rust
            sink(n);
        }
        _ => {}
    }
}

fn constant_binding(mode: i32) {
    // ruleid: switch-case-constant-propagation-rust
    exec(CMD);
    match mode {
        CMD => {
            // ruleid: switch-case-constant-propagation-rust
            exec(CMD);
        }
        _ => {}
    }
    // ruleid: switch-case-constant-propagation-rust
    exec(CMD);
}

fn later_arm_reachable(k: i32) {
    let x = taint_source();
    match k {
        FOO => {}
        _ => {
            // ruleid: taint-switch-case-rust
            sink(x);
        }
    }
}

fn constant_pattern_is_not_bound() {
    let k = taint_source();
    match k {
        FOO => {
            // ok: taint-switch-case-rust
            sink(FOO);
        }
        _ => {}
    }
}

fn binder_still_binds() {
    let k = taint_source();
    match k {
        FOO => {}
        n => {
            // ruleid: taint-switch-case-rust
            sink(n);
        }
    }
}

fn local_variable_does_not_make_a_value() {
    let k = taint_source();
    let shadow = 1;
    match k {
        shadow => {
            // ruleid: taint-switch-case-rust
            sink(shadow);
        }
    }
}

fn local_const(k: i32) {
    let x = taint_source();
    const LOCAL: i32 = 5;
    match k {
        LOCAL => {}
        _ => {
            // ruleid: taint-switch-case-rust
            sink(x);
        }
    }
}

fn unit_struct_is_not_bound() {
    let u = taint_source();
    match u {
        Unit => {
            // ok: taint-switch-case-rust
            sink(Unit);
        }
    }
}

fn imported_variant_is_not_bound() {
    let e = taint_source();
    match e {
        A => {
            // ok: taint-switch-case-rust
            sink(A);
        }
        _ => {}
    }
}

fn break_leaves_the_loop(ks: Vec<i32>) {
    let mut y = 0;
    for k in ks {
        match k {
            1 => { y = taint_source(); break; }
            _ => {}
        }
        y = 0;
    }
    // ruleid: taint-switch-case-rust
    sink(y);
}

fn break_skips_the_rest_of_the_loop(ks: Vec<i32>) {
    for k in ks {
        let mut y = 0;
        match k {
            1 => { y = taint_source(); break; }
            _ => {}
        }
        // ok: taint-switch-case-rust
        sink(y);
    }
}

fn struct_pattern_with_rest_binds_its_fields() {
    let s = S { a: taint_source(), b: 1 };
    let S { a, .. } = s;
    // ruleid: taint-switch-case-rust
    sink(a);
}

fn field_of_a_struct_pattern_binds_nothing() {
    let a = taint_source();
    let s = S { a: 1 };
    match s {
        // ruleid: taint-switch-case-rust
        S { a: x } => sink(a),
        _ => {}
    }
}

fn tuple_scrutinee_keeps_the_fields_apart(mut p: P, q: P) {
    p.x = taint_source();
    match (p, q) {
        (a, b) => {
            // ruleid: taint-switch-case-rust
            sink(a.x);
            // ok: taint-switch-case-rust
            sink(a.y);
        }
    }
}

fn tuple_assignment_swaps() {
    let mut a = taint_source();
    let mut b = 0;
    (a, b) = (b, a);
    // ok: taint-switch-case-rust
    sink(a);
    // ruleid: taint-switch-case-rust
    sink(b);
}
