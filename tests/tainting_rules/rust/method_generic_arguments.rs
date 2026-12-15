// The member of a method call with generic arguments is not the local of
// the same identifier.
fn member_is_not_the_local(ctx: Ctx) {
    let data = source();
    let pool = ctx.data::<Pool>();
    // ok: taint
    sink(pool);
}

fn receiver_is_tainted() {
    let ctx = source();
    let pool = ctx.data::<Pool>();
    // ruleid: taint
    sink(pool);
}
