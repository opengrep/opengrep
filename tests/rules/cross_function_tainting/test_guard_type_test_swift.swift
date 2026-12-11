// A test of one type and a test of another type are different conditions;
// two tests of the same type are one condition.

func tainted(x: Any, y: String) {
    if x is String {
        a()
    } else if x is Int {
        // ruleid: test-guard-type-test-swift
        sink(y)
    }
}

func sameType(x: Any, y: String) {
    if x is String {
        a()
    } else if x is String {
        // ok: test-guard-type-test-swift
        sink(y)
    }
}

func calls() {
    tainted(x: 1, y: source())
    sameType(x: 1, y: source())
}
