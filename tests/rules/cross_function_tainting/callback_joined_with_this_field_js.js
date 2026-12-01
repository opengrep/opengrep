class Runner {
  constructor() {
    this.fallback = function (z) { return z; };
  }
  run(callback, c) {
    let f = this.fallback;
    if (c) {
      f = callback;
    }
    f(source());
  }
}

function sinking(x) {
  // ruleid: callback-joined-with-this-field
  sink(x);
}

function quiet(x) {
  // ok: callback-joined-with-this-field
  sink("fixed");
}

function caller(c) {
  const r = new Runner();
  r.run(sinking, c);
  r.run(quiet, c);
}
