class C
{
    void F(object o)
    {
        // ERROR:
        var (m, n, p) = o;
        var(ref m, n) = o;
        if (o is (1, 2)) { }
    }
}
