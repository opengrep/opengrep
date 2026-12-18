class E {
  E(x: string) {
    // ok: ts-method-with-class-name
    sink(x);
  }
}

class F {
  F(x: string) {
    // ruleid: ts-method-with-class-name
    sink(x);
  }
}

const q = new E(source());

function main() {
  const w = new E(source());
  const f = new F("a");
  f.F(source());
}
