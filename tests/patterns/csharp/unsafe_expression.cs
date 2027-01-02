class C
{
    int F(int* p, int x)
    {
        // ERROR:
        var a = unsafe(*p);
        // ERROR:
        var b = unsafe(p[x]);
        var c = checked(x + 1);
        var d = *p;
        return a + b;
    }
}
