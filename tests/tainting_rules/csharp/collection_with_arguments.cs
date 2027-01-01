class C
{
  void Argument()
  {
    var s = source();
    // ruleid: taint
    List<int> a = [with(capacity: sink(s)), 1];
  }

  void Collection()
  {
    var s = source();
    List<int> b = [with(s), 1];
    // ruleid: taint
    sink(b);
  }

  void Clean()
  {
    var s = source();
    List<int> c = [with(capacity: 4), 1];
    // ok: taint
    sink(c);
  }
}
