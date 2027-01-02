class C
{
    void F(object o)
    {
        // ERROR:
        var a = o is { Name: "a", Age: 3 };
        var b = o is { Age: 3 };
    }
}
