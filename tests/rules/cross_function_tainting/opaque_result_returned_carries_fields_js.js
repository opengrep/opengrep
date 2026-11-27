function wrapped(o) {
  return wrap(o);
}

function tainted() {
  const o = {};
  o.bad = source();
  // ruleid: opaque-result-returned-carries-fields
  sink(wrapped(o));
}

function cleanField() {
  const o = {};
  o.bad = "fixed";
  // ok: opaque-result-returned-carries-fields
  sink(wrapped(o));
}
