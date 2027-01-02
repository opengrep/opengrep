class C
{
    void F(object o)
    {
        // ERROR:
        var a = o is (int, (A, B)) t;
        // ERROR:
        var b = o is (int, (A, int) y) t;
        var c = o is (int, (A, B) x);
    }
}
