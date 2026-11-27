class ThisPropertyNestedRead {
  X x;

  void useNested() {
    // ok: this-property-nested-read
    sink(this.x.y);
  }

  void taintSibling() {
    this.x.z = source();
    this.useNested();
  }

  void useTainted() {
    // ruleid: this-property-nested-read
    sink(this.x.y);
  }

  void taintRead() {
    this.x.y = source();
    this.useTainted();
  }
}
