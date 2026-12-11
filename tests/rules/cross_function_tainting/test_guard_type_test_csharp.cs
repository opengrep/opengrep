// A test of one type and a test of another type are different conditions;
// two tests of the same type are one condition.

class C {
    void Tainted(object x, string y) {
        if (x is string) {
            a();
        } else if (x is int) {
            // ruleid: test-guard-type-test-csharp
            sink(y);
        }
    }

    void SameType(object x, string y) {
        if (x is string) {
            a();
        } else if (x is string) {
            // ok: test-guard-type-test-csharp
            sink(y);
        }
    }

    void Calls() {
        Tainted(1, source());
        SameType(1, source());
    }
}
