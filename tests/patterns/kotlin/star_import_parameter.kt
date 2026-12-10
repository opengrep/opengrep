import a.b.*

fun unbound() {
    // ERROR:
    use(helper)
}

// The parameter shadows the star import.
fun shadowed(helper: Int) {
    use(helper)
}
