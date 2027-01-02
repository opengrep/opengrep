class C
{
    bool F(Kind k)
    {
        // ERROR:
        var a = k is Kind.Unknown;
        var b = k is Kind.Known;
        return a;
    }
}
