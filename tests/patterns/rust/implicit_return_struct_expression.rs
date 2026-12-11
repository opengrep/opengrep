fn fields(db: Db) -> Ctx {
  // ERROR:
  Ctx { db }
}

fn fields_and_base(db: Db, other: Ctx) -> Ctx {
  // ERROR:
  Ctx { db, ..other }
}

fn not_the_last_statement(db: Db) {
  let ctx = Ctx { db };
  // ERROR:
  done()
}
