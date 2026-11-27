class C {
  String run(Opts p) {
    return p.getHandler().apply(source());
  }

  String control(Opts p) {
    return p.getHandler().apply("constant");
  }

  void m(Opts o) {
    // ruleid: getter-result-callback
    sink(run(o));
    // ok: getter-result-callback
    sink(control(o));
  }
}
