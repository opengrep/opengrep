function f() {
  const c = { src: source(), f1: 1, f2: 2, f3: 3, f4: 4, f5: 5, f6: 6, f7: 7, f8: 8, f9: 9, f10: 10 };
  c.other = clean();
  // ruleid: taint
  sink(c.src);
  // ok: taint
  sink(c.f1);
}
