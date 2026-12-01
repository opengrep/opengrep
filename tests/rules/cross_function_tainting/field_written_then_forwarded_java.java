class FieldWrittenThenForwarded {
  String readThroughUnknown(P p) {
    Q v = unknown(p);
    return v.a;
  }

  String writeThenForward(P r) {
    r.b = "fixed";
    return readThroughUnknown(r);
  }

  void forwardedFieldTainted() {
    P d = new P();
    d.a = source();
    // ruleid: field-written-then-forwarded
    sink(writeThenForward(d));
  }

  void nothingTainted() {
    P d = new P();
    d.a = "fixed";
    // ok: field-written-then-forwarded
    sink(writeThenForward(d));
  }
}
