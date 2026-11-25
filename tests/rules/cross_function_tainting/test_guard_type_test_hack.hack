<?hh
// A test of one type and a test of another type are different conditions.

function tainted(mixed $x, string $y): void {
  if ($x is string) {
    a();
  } else if ($x is int) {
    // ruleid: test-guard-type-test-hack
    sink($y);
  }
}

function clean(mixed $x, string $y): void {
  if ($x is string) {
    a();
  } else if ($x is int) {
    // ok: test-guard-type-test-hack
    sink($y);
  }
}

function calls(): void {
  tainted(1, source());
  clean(1, "constant");
}
