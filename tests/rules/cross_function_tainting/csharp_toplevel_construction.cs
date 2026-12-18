var q = new Used(Source());
var r = new Unused(Source());

class Used
{
    public Used(string x)
    {
        // ruleid: csharp-toplevel-construction
        Sink(x);
    }
}

class Unused
{
    public Unused(string x)
    {
        // ok: csharp-toplevel-construction
        Sink("a");
    }
}
