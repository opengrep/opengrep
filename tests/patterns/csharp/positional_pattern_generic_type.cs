class C
{
    void F(object o)
    {
        var a = o is (List<int>, string) t;
        // ERROR:
        var b = o is (List<string>, string) u;
    }
}
