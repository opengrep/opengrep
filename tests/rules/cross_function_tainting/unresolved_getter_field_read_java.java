class M {
  String readName(Req r) {
    User u = r.getUser();
    return u.name;
  }

  void otherFieldTainted() {
    Req r = new Req();
    r.user = new User();
    r.user.email = source();
    // ok: unresolved-getter-field-read
    sink(readName(r));
  }

  void fieldTainted() {
    Req r = new Req();
    r.user = new User();
    r.user.name = source();
    // ruleid: unresolved-getter-field-read
    sink(readName(r));
  }
}
