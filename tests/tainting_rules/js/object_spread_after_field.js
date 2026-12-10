// A spread writes the keys of its value: a field written before it keeps its
// own value unless the spread value may have that key.
function spreadOfObjectWithOtherField() {
  const d = {secret: source()};
  const x = {safe: "ok", ...d};
  // ok: taint
  sink(x.safe);
  // ruleid: taint
  sink(x.secret);
}

function spreadOfTaintedValue() {
  const x = {safe: "ok", ...source()};
  // ruleid: taint
  sink(x.safe);
}
