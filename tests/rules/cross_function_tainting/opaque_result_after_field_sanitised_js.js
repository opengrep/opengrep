function sanitisedThenWrapped(o) {
  o.x = clean(o.x);
  return wrap(o).x;
}

function wrapped(o) {
  return wrap(o).x;
}

function sanitisedFieldTainted() {
  const o = {};
  o.x = source();
  // ok: opaque-result-after-field-sanitised
  sink(sanitisedThenWrapped(o));
}

function fieldTaintedWithoutSanitiser() {
  const o = {};
  o.x = source();
  // ruleid: opaque-result-after-field-sanitised
  sink(wrapped(o));
}

function otherFieldTainted() {
  const o = {};
  o.y = source();
  // ruleid: opaque-result-after-field-sanitised
  sink(sanitisedThenWrapped(o));
}

function noFieldTainted() {
  const o = {};
  o.x = "safe";
  // ok: opaque-result-after-field-sanitised
  sink(sanitisedThenWrapped(o));
}
