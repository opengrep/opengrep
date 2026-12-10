import a.b._

object Main {
  def unbound(): Unit = {
    // ERROR:
    use(helper)
  }

  // The parameter shadows the wildcard import.
  def shadowed(helper: Int): Unit = {
    use(helper)
  }
}
