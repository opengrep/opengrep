function taintedFieldIsOverridden() {
  const base = make();
  base.a = source();
  const s = { ...base, a: "k" };
  // ok: taint
  sink(s.b);
  // ok: taint
  sink(s);
}

function taintedFieldIsKept() {
  const base = make();
  base.b = source();
  const s = { ...base, a: "k" };
  // ruleid: taint
  sink(s);
}
