// A test of one type and a test of another type are different conditions;
// two tests of the same type are one condition.

public class C {
    public void tainted(Object x, String y) {
        if (x instanceof String) {
            a();
        } else if (x instanceof Integer) {
            // ruleid: test-guard-type-test-apex
            sink(y);
        }
    }

    public void sameType(Object x, String y) {
        if (x instanceof String) {
            a();
        } else if (x instanceof String) {
            // ok: test-guard-type-test-apex
            sink(y);
        }
    }

    public void calls() {
        tainted(1, source());
        sameType(1, source());
    }
}
