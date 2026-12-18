class Used {
  constructor(x: string) {
    // ruleid: ts-toplevel-construction
    sink(x);
  }
}

class Unused {
  constructor(x: string) {
    // ok: ts-toplevel-construction
    sink("a");
  }
}

const q = new Used(source());
const r = new Unused(source());
