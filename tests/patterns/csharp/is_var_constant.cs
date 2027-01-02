class C
{
    void F(object o)
    {
        // ERROR:
        var a = o is var;
        var b = o is int;
    }
}
