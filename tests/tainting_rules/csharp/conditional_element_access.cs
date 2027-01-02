class C
{
  void F(HttpContext ctx, string d)
  {
    // ruleid: taint
    sink("select " + ctx.Session?["id"]);
    var id = d ?? ctx.Session?["id"];
    // ruleid: taint
    sink(id);
    // ok: taint
    sink("select " + ctx.Other?["id"]);
  }
}
