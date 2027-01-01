class C
{
  void Declaration()
  {
    object x = source();
    if (x is (string s, int))
    {
      // ruleid: taint
      sink(s);
    }
  }

  void Clean()
  {
    object x = source();
    if (x is (string s, int))
    {
      // ok: taint
      sink("k");
    }
  }
}
