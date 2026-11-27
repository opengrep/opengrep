class NestedParameterFieldRead {
  String readNested(P o) {
    o.c = "fixed";
    return o.a.b;
  }

  void nestedFieldTainted() {
    P o = new P();
    o.a.b = source();
    // ruleid: nested-parameter-field-read
    sink(readNested(o));
  }

  void siblingFieldTainted() {
    P o = new P();
    o.a.d = source();
    // ok: nested-parameter-field-read
    sink(readNested(o));
  }
}
