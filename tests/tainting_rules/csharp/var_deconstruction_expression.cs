class C
{
  void Deconstruction()
  {
    var z = (var (a, b) = source());
    // ruleid: taint
    sink(a);
  }

  void Call()
  {
    int a = 0;
    var(ref a, b) = source();
    // ok: taint
    sink(a);
  }
}
