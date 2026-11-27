class OpaqueResultReturnedCarriesFields {
  Q wrapped(P o) {
    return wrap(o);
  }

  void tainted() {
    P o = new P();
    o.bad = source();
    // ruleid: opaque-result-returned-carries-fields
    sink(wrapped(o));
  }

  void cleanField() {
    P o = new P();
    o.bad = "fixed";
    // ok: opaque-result-returned-carries-fields
    sink(wrapped(o));
  }
}
