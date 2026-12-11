// A test of one type and a test of another type are different conditions.

void tainted(Object x, String y) {
  if (x is String) {
    a();
  } else if (x is int) {
    // ruleid: test-guard-type-test-dart
    sink(y);
  }
}

void clean(Object x, String y) {
  if (x is String) {
    a();
  } else if (x is int) {
    // ok: test-guard-type-test-dart
    sink(y);
  }
}

// Two tests of the same type are one condition: the second branch is not
// taken.
void sameType(Object x, String y) {
  if (x is String) {
    a();
  } else if (x is String) {
    // ok: test-guard-type-test-dart
    sink(y);
  }
}

void calls() {
  tainted(1, source());
  clean(1, "constant");
  sameType(1, source());
}
