function spreadAfterAnEntry() {
  const d = {a: 1, ...taint_source()};
  // ruleid: taint-object-spread-ts
  sink(d.a);
}

function spreadBeforeAnEntry() {
  const d = {...taint_source(), a: 1};
  // ok: taint-object-spread-ts
  sink(d.a);
}

function untaintedSpread(o: any) {
  const d = {a: 1, ...o};
  // ok: taint-object-spread-ts
  sink(d.a);
}
