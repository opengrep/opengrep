class C
{
    void F(object o)
    {
        // ERROR:
        var a = o is (int, A y) t;
        // ERROR:
        var b = o is (int, (A, int)[] y) t;
        var c = o is (int x, A y) t;
    }
}
