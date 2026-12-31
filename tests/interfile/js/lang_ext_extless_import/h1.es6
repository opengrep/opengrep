export function helper(x) {
  // ruleid: test
  sink(x);
}

export function helperConstant() {
  // ok: test
  sink("constant");
}
