class E {
  def E(x: String): Unit = {
    // ok: scala-method-with-class-name
    sink(x)
  }
}

class F {
  def F(x: String): Unit = {
    // ruleid: scala-method-with-class-name
    sink(x)
  }
}

object Main {
  val q = new E(source())

  def main(): Unit = {
    val w = new E(source())
    val f = new F()
    f.F(source())
  }
}
