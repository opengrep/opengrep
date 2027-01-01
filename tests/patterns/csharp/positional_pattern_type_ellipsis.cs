class C
{
    void F(object o)
    {
        // ERROR:
        var a = o is (int, string);
        var b = o is (string, int);
    }
}
