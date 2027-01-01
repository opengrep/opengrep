class C
{
    string F(bool ok, Builder b)
    {
        // ERROR:
        var x = ok ? b.Start().Finish() : null;
        // ERROR:
        var y = ok ? b.Finish() : null;
        var z = ok ? b.Start() : null;
        return x;
    }
}
