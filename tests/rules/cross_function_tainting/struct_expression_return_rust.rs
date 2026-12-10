// The value of a function whose last expression is a struct expression.
fn fields(db: Db) -> Ctx {
    Ctx { db }
}

fn fields_and_base(db: Db, other: Ctx) -> Ctx {
    Ctx { db, ..other }
}

fn tainted_field() {
    let ctx = fields(source());
    // ruleid: struct_expression_return_rust
    sink(ctx);
}

fn tainted_field_with_base(other: Ctx) {
    let ctx = fields_and_base(source(), other);
    // ruleid: struct_expression_return_rust
    sink(ctx);
}

fn clean_field(db: Db) {
    let ctx = fields(db);
    // ok: struct_expression_return_rust
    sink(ctx);
}
