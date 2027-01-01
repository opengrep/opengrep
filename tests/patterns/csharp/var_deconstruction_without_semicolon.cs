class C
{
    void F(object o)
    {
        // ERROR:
        var (m, n) = o;
        M(m, n) = o;
        if (o is (1, 2)) { }
        if (o is (int x, string y)) { }
    }
}
