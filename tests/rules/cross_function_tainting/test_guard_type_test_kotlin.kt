// A test of one type and a test of another type are different conditions.

fun tainted(x: Any, y: String) {
    if (x is String) {
        a()
    } else if (x is Int) {
        // ruleid: test-guard-type-test-kotlin
        sink(y)
    }
}

fun clean(x: Any, y: String) {
    if (x is String) {
        a()
    } else if (x is Int) {
        // ok: test-guard-type-test-kotlin
        sink(y)
    }
}

fun calls() {
    tainted(1, source())
    clean(1, "constant")
}
