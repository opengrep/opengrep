class C
{
    void F(object o)
    {
        // ERROR:
        if (o is (1, 2)) { }
        // ERROR:
        if (o is (int x, string y, bool z)) { }
        if (o is { Length: 1 }) { }
        if (o is int) { }
    }
}
