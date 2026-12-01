class OpaqueResultAfterFieldSanitised {
  String sanitisedThenWrapped(P o) {
    o.x = clean(o.x);
    return wrap(o).x;
  }

  String wrapped(P o) {
    return wrap(o).x;
  }

  void sanitisedFieldTainted() {
    P o = new P();
    o.x = source();
    // ok: opaque-result-after-field-sanitised
    sink(sanitisedThenWrapped(o));
  }

  void fieldTaintedWithoutSanitiser() {
    P o = new P();
    o.x = source();
    // ruleid: opaque-result-after-field-sanitised
    sink(wrapped(o));
  }

  void otherFieldTainted() {
    P o = new P();
    o.y = source();
    // ruleid: opaque-result-after-field-sanitised
    sink(sanitisedThenWrapped(o));
  }

  void noFieldTainted() {
    P o = new P();
    o.x = "safe";
    // ok: opaque-result-after-field-sanitised
    sink(sanitisedThenWrapped(o));
  }
}
